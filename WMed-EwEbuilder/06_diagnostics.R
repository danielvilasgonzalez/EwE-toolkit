## WMed-EwEbuilder - building Ecopath with Ecosim inputs for the Western Mediterranean
## (biomass, fisheries, P/B, Q/B, traits and diets). This file: 06_diagnostics.R
## Saving figures: ggsave() comes from shared/figure_style.R (loaded with the
## folders below), so every figure gets the same text sizes, frame, colours
## and pixel width. Do not define a local ggsave() here.
if (!exists("PLOT_DPI", envir = .GlobalEnv, inherits = FALSE)) PLOT_DPI <- 300

## --- Folders on any laptop (wmed_paths.R) ----------------------------------
## When this script runs on its own (out_dir/pcloud_dir/git_dir not set by
## run_pipeline_demo.R), find the folders on this computer: config.local.R,
## then config.R, then the standard pCloud Drive location (see wmed_paths.R).
if (!exists("out_dir", envir = .GlobalEnv, inherits = FALSE)) local({
  d <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) NA_character_)
  if (is.na(d)) d <- if (file.exists("wmed_paths.R")) getwd() else file.path(getwd(), "WMed-EwEbuilder")
  if (file.exists(file.path(d, "wmed_paths.R"))) { source(file.path(d, "wmed_paths.R"), local = TRUE); wmed_set_paths(git_dir = dirname(d)) }
})

## --- Reset any logging left over from a previous run in this R session -
## Each script replaces message() with a version that also writes to its
## log file. If R restores an old workspace (.RData) or a previous run
## stopped early, that replacement survives pointing at a CLOSED log
## connection, and the very first message() fails with
## "sink(.run_log_con, split = TRUE): invalid connection". Remove it and
## close any open sinks before anything else runs.
if (exists("message", envir = .GlobalEnv, inherits = FALSE)) rm("message", envir = .GlobalEnv)
while (sink.number() > 0) sink()
## -----------------------------------------------------------------------

## =================================================================
## PIPELINE STEP 5 - run AFTER 01_biomass.R /
## 02_fisheries.R / 03_pbqb-traits.R / 04_diets.R have written (or
## re-written) ecopath_ecosim_inputs.xlsx.
##
## Per "can you work on the validation code, including some
## validation process ... like the comparison with the input values
## from the old west med [workbook] ... in sheet estimates, and other
## validation in the ewe manual and this points i highlighted."
##
## Two jobs:
##   STEP A - compare this pipeline's new Ecopath_B/Ecopath_L/
##            Ecopath_Di/Ecopath_PBQB values against the OLD West Med
##            model's own "estimates" sheet, FG by FG, and flag large
##            deviations - NOT a pass/fail gate, a REVIEW prompt (a
##            real difference can be a real improvement, e.g. the
##            literature-sourced biomass fixes; the point is
##            to surface every large difference so a human decides
##            which number is right).
##   STEP B - consolidate every plausibility/validation REVIEW csv this
##            pipeline already writes (PB/QB/GE bounds, diet-matrix
##            column-sum/cannibalism, EcoBase-fallback rejections, the
##            fleet-coverage check, temporal-mismatch flags, etc. - see
##            pipeline_code_review_and_validation_findings.md and
##            the EwE User Guide compliance review (project documentation) for the
##            full list these come from) into ONE summary table, since
##            today they only exist as separate files scattered across
##            each script's own output subfolder with nothing tying
##            them together.
##
## This script does NOT re-implement checks that already live inside
## 01_biomass.R/02_fisheries.R/03_pbqb-traits.R/04_diets.R (PB/QB/GE
## plausibility, diet-sum, EcoBase-fallback plausibility, group
## ordering, cannibalism) - it only READS what they already wrote.
## Still-open EwE User Guide gaps NOT covered anywhere in this pipeline
## yet (see the EwE User Guide compliance review (project documentation)): discard
## mortality rate (no column for it anywhere in the 9-sheet workbook
## contract - a scope decision, not a bug, left as a project decision
## whether it belongs in this pipeline's output at all) and formal
## multi-stanza input blocks (hake juvenile/adult B, catch split and
## VBGF parameters exist - hake_multistanza_parameters.csv,
## hake_stanza_stock_assessment_REVIEW.csv - but no EwE stanza block is
## written to the workbook).
## =================================================================

## STEP C (further below) builds an actual plot for every check this
## script can interpret, plus the PB/QB/F/method-comparison plots
## (fg_pb_qb_scatter.png, F_by_fg.png, PQ_ratio_by_fg.png, the fish PB/QB
## method-comparison plots, FG_PB_QB_comparison*.png) built directly from
## 03_pbqb-traits.R's own CSVs, and the standalone PNGs 04_diets.R and
## 01_biomass.R produce (diet_matrix_heatmap.png, biomass_by_fg_source.png)
## - compiling all of it into ONE multi-page PDF, `validation_plots_ALL.pdf`,
## so there's a single file to look through instead of hunting across
## every script's own plot folder. `validation_summary_ALL.csv` (STEP B)
## is kept alongside it as a plain-text index of the same checks, for
## grepping/filtering rather than paging through.

## =================================================================
## NOTATION, EQUATIONS AND DATA SOURCES (06_diagnostics.R)
## -----------------------------------------------------------------
## Reference model: Western Mediterranean 1995 Ecopath model
## (Coll & Steenbeek; WMed_EwE.xlsx "estimates" sheet, model area
## A_old = 846,002 km2). New model area A_new = sum of strata_area_by_
## area.csv (MEDITS 10-800 m strata of the model GSAs).
##  ratio = X_new / X_old (same units, t/km2 of each model's own area)
##  X_old on new area = X_old x A_old / A_new (same total tonnes)
##  ratio_same_total = X_new / (X_old x A_old / A_new)
## Flags: ratio outside [VALIDATION_RATIO_LOW, VALIDATION_RATIO_HIGH],
## values appearing/disappearing, P/Q outside 0.05-0.3 (Christensen,
## Walters & Pauly 2005, EwE User Guide), diet columns not summing to 1,
## cannibalism > 0.1 (same guide).
## Old -> new FG crosswalk (old_to_new_fg_crosswalk.csv): many old -> one
## new summed (P/B, Q/B biomass-weighted); one old -> several new
## compared against the sum of the new FGs.
## =================================================================

pkgs <- c("data.table", "openxlsx", "ggplot2", "png", "patchwork")
new_pkgs <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(new_pkgs) > 0) install.packages(new_pkgs)
invisible(lapply(pkgs, library, character.only = TRUE))

## =================================================================
## STEP 1: Configuration - same out_dir/pcloud_dir/git_dir convention
## as every other script in this pipeline (pre-set by a driver script,
## hardcoded per-machine defaults, or an interactive RStudio picker).
## =================================================================
if (exists("out_dir", envir = .GlobalEnv, inherits = FALSE) &&
    exists("pcloud_dir", envir = .GlobalEnv, inherits = FALSE) &&
    exists("git_dir", envir = .GlobalEnv, inherits = FALSE)) {
  message("[06_diagnostics.R] Using pre-set out_dir/pcloud_dir/git_dir from calling environment:\n  out_dir  = ", out_dir, "\n  pcloud_dir = ", pcloud_dir, "\n  git_dir  = ", git_dir)
  if (!dir.exists(out_dir)) {
    stop("[06_diagnostics.R] out_dir was pre-set by the calling script but doesn't exist on this machine: \"",
         out_dir, "\". Fix it in the driver script (e.g. run_pipeline_demo.R) before sourcing this file.")
  }
} else if (isTRUE(local({   # run on its own: folders from wmed_paths.R (config.local.R, config.R, or the standard pCloud place)
  .d <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) getwd())
  if (!file.exists(file.path(.d, "wmed_paths.R"))) .d <- getwd()
  file.exists(file.path(.d, "wmed_paths.R")) && {
    source(file.path(.d, "wmed_paths.R"), local = TRUE)
    isTRUE(wmed_set_paths(dirname(.d))$ok)
  }
}))) {
} else {
  if (!requireNamespace("rstudioapi", quietly = TRUE) || !rstudioapi::isAvailable()) {
    stop("This script requires RStudio. Please select the output directory manually.")
  }
  rstudioapi::showQuestion(title = "Select Output Directory",
                           message = "Please select the directory where output files and intermediate results are saved (same folder 01_biomass.R etc. wrote to).")
  out_dir <- rstudioapi::selectDirectory()
  if (is.null(out_dir) || out_dir == "" || !dir.exists(out_dir)) stop("No valid output directory selected.")
  
  rstudioapi::showQuestion(title = "Select pCloud EwE West Med Directory",
                           message = "Please select the location of the pCloud Drive/EwE Western Med 2026 folder.")
  pcloud_dir <- rstudioapi::selectDirectory()
  if (is.null(pcloud_dir) || pcloud_dir == "" || !dir.exists(pcloud_dir)) stop("No valid pcloud directory selected.")
  
  rstudioapi::showQuestion(title = "Select the WMed-EwEbuilder repository folder",
                           message = "Please select the directory where you cloned the WMed-EwEbuilder repository.")
  git_dir <- rstudioapi::selectDirectory()
  if (is.null(git_dir) || git_dir == "" || !dir.exists(git_dir)) stop("No valid Github directory selected.")
}

## --- Run log (plain text, for sharing/debugging) ------------------------
## One log per script per day (YYYYMMDD_<script>_log.txt): a rerun on the
## same day overwrites it; the run start time is the first line.
.wm_logs <- function(o) { d <- file.path(o, "logs"); dir.create(d, showWarnings = FALSE, recursive = TRUE); d }   # logs/ of the output folder
.run_log_path <- file.path(.wm_logs(out_dir), paste0(format(Sys.Date(), "%Y%m%d"), "_06_diagnostics_log.txt"))
.run_log_con  <- file(.run_log_path, open = "wt")
sink(.run_log_con, split = TRUE)  # stdout (cat/print): teed to console + file
cat("Run started:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
## R errors normally only reach the console; also write the error message
## into this log so a stopped run shows why in the log file.
options(error = function() {   # write errors to the step log while it is open; switch itself off afterwards
  if (isTRUE(tryCatch(isOpen(.run_log_con), error = function(e) FALSE))) try(cat("\nERROR: ", geterrmessage(), file = .run_log_con), silent = TRUE) else options(error = NULL)
})
## Deliberately NOT sinking the message/stderr stream: sink(type = "message")
## has previously been seen to silently swallow ALL console output, including
## real errors, if anything goes wrong with the redirect - exactly the
## "script just stops, no warning" failure mode. Mirror message() into the
## log file by wrapping the function itself instead, leaving real
## message()/stop() error visibility completely untouched.
.orig_message <- base::message
assign("message", function(..., domain = NULL, appendLF = TRUE) {
  ## Pop the output sink before writing directly to its own connection,
  ## then restore it - writing to a connection that's an ACTIVE split
  ## sink target echoes that write back to the real console too, which
  ## would double-print every message() call there (confirmed by testing).
  sink()
  try(cat(paste0(..., collapse = ""), if (appendLF) "\n" else "",
          sep = "", file = .run_log_con), silent = TRUE)
  try(sink(.run_log_con, split = TRUE), silent = TRUE)  # never let a closed log connection break message()
  .orig_message(..., domain = domain, appendLF = appendLF)
}, envir = .GlobalEnv)
message("[Log] This run's console output is also being written to: ", .run_log_path)

if (!exists("ECOPATH_WORKBOOK_PATH", envir = .GlobalEnv, inherits = FALSE)) ECOPATH_WORKBOOK_PATH <- file.path(out_dir, "ecopath_ecosim_inputs.xlsx")
## Always reassigned (never inherited from 01-04 in the same R session -
## inheriting sent validation output into output/pbqb-traits).
csv_out_dir <- file.path(out_dir, "validation")
source(file.path(git_dir, "WMed-EwEbuilder", "lib_output_tidy.R")); wmed_restore_intermediate(out_dir)   # intermediate tables back in place (see lib_output_tidy.R)
if (!exists("wm_theme", mode = "function")) source(file.path(git_dir, "shared", "figure_style.R"))   # shared figure style (wm_theme)
if (!dir.exists(csv_out_dir)) dir.create(csv_out_dir, recursive = TRUE)
## Matches the folder convention in output_subfolder_refactor_notes.md -
## every validation-type plot for reviewing Ecopath inputs, including
## the PB/QB/F/method-comparison plots this script itself builds
## further below, lands in one place: out_dir/plots/validation.
plot_dir <- file.path(out_dir, "plots", "validation")
if (!dir.exists(plot_dir)) dir.create(plot_dir, recursive = TRUE)

## The OLD West Med model workbook, sheet "estimates" - the comparison
## baseline. Per project decision ("it should come from the pclouddir
## to allow other to run it"), this
## is derived from pcloud_dir - the same shared pCloud folder every
## other script in this pipeline already resolves per-machine - rather
## than a second, separate hardcoded absolute machine path. Falls back
## to an RStudio file picker, same "ask rather than crash" convention
## used everywhere else here, if it isn't at the expected place within
## pcloud_dir.
if (!exists("OLD_WMED_WORKBOOK_PATH", envir = .GlobalEnv, inherits = FALSE)) {
  pcloud_default <- file.path(pcloud_dir, "data", "WMed_EwE.xlsx")
  if (file.exists(pcloud_default)) {
    OLD_WMED_WORKBOOK_PATH <- pcloud_default
  } else if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    rstudioapi::showQuestion(title = "Select the OLD West Med workbook",
                             message = "Please select the old WMed_EwE.xlsx file (the one with the 'estimates' sheet) to validate against.")
    OLD_WMED_WORKBOOK_PATH <- rstudioapi::selectFile(caption = "Select WMed_EwE.xlsx", filter = "Excel Files (*.xlsx)")
    if (is.null(OLD_WMED_WORKBOOK_PATH) || OLD_WMED_WORKBOOK_PATH == "") stop("No old-workbook file selected.")
  } else {
    stop("[06_diagnostics.R] OLD_WMED_WORKBOOK_PATH not set, the expected path within pcloud_dir (",
         pcloud_default, ") doesn't exist, and RStudio isn't available for an interactive picker.",
         " Set OLD_WMED_WORKBOOK_PATH explicitly before sourcing this file.")
  }
}
if (!exists("OLD_WMED_ESTIMATES_SHEET", envir = .GlobalEnv, inherits = FALSE)) OLD_WMED_ESTIMATES_SHEET <- "estimates"

## Review thresholds - adjustable constants, not tuned against a real
## distribution. A ratio this far from 1 (new/old) gets
## flagged for a human look; it is NOT evidence the new value is wrong
## - many of the pipeline's fixes (real literature citations replacing
## a generic EcoBase-fallback guess, the FG_spp architecture switch,
## the temporal-baseline corrections) are EXPECTED to move some FGs
## a long way from the old workbook's own figure.
if (!exists("VALIDATION_RATIO_HIGH", envir = .GlobalEnv, inherits = FALSE)) VALIDATION_RATIO_HIGH <- 2
if (!exists("VALIDATION_RATIO_LOW",  envir = .GlobalEnv, inherits = FALSE)) VALIDATION_RATIO_LOW  <- 0.5
## Fuzzy FG-name matching tolerance (base R agrep's max.distance, as a
## fraction of pattern length) - used only for names that don't match
## exactly after normalization, e.g. "Sardine" (old) vs "European
## sardine" (new). Kept deliberately tight so it doesn't produce a
## false match between two genuinely different FGs.
if (!exists("VALIDATION_FUZZY_MAX_DIST", envir = .GlobalEnv, inherits = FALSE)) VALIDATION_FUZZY_MAX_DIST <- 0.15

## Same lightweight column-alias resolver used throughout this codebase
## (01_biomass.R/02_fisheries.R each carry their own copy under the
## same name) - kept local here too rather than sourcing another
## script just for this one helper.
## Handles R's make.names() mangling, not just spaces: make.names()
## mangles EVERY character it doesn't allow in a name into a dot -
## e.g. make.names("Biomass (t/km^2)") -> "Biomass..t.km.2.". The
## biomass/PB/QB/landings/discards aliases all contain "(", ")", "/",
## "^", so this strips down to alphanumeric characters only (letters +
## digits, lowercased) on BOTH sides before comparing, matching
## regardless of whether the sheet was read with its original
## punctuated headers or make.names()-mangled ones.
norm_colname <- function(x) tolower(gsub("[^[:alnum:]]+", "", x))
resolve_col <- function(dt_names, aliases) {
  hit <- aliases[norm_colname(aliases) %in% norm_colname(dt_names)]
  if (length(hit) == 0) return(NA_character_)
  dt_names[norm_colname(dt_names) == norm_colname(hit[1])][1]
}

## "+" counts as punctuation too: an FG renamed "Sparidae+" -> "Sparidae"
## (or the reverse) still matches the crosswalks and the other models
normalize_name <- function(x) tolower(trimws(gsub("[[:space:]]+", " ", gsub("[._+-]+", " ", x))))

## VALIDATION_REFERENCE_DIR: hand-typed reference/lookup tables for
## this script, externalized to CSV so they're editable without
## touching code - same convention as read_medits_reference()/
## MEDITS_REFERENCE_DIR in 01_biomass.R, read_fisheries_reference()/
## FISHERIES_REFERENCE_DIR in 02_fisheries.R, and read_pbqb_reference()/
## PBQB_REFERENCE_DIR in 03_pbqb-traits.R.
VALIDATION_REFERENCE_DIR <- file.path(pcloud_dir, "data/Complementary data/validation_reference_tables")
read_validation_reference <- function(filename, required_cols = NULL) {
  path <- file.path(VALIDATION_REFERENCE_DIR, filename)
  if (!file.exists(path)) {
    stop("[read_validation_reference] Reference table not found: \"", path, "\".")
  }
  dt <- fread(path, encoding = "UTF-8")
  if (!is.null(required_cols) && !all(required_cols %in% names(dt))) {
    stop("[read_validation_reference] \"", filename, "\" is missing required column(s): ",
         paste(setdiff(required_cols, names(dt)), collapse = ", "))
  }
  dt
}

message("\n[06_diagnostics.R] STEP A - comparing new pipeline output against the old West Med workbook's '",
        OLD_WMED_ESTIMATES_SHEET, "' sheet (", OLD_WMED_WORKBOOK_PATH, ").")

## =================================================================
## STEP A1: read the new pipeline's own Ecopath_B / Ecopath_L /
## Ecopath_Di / Ecopath_PBQB sheets, straight from the shared workbook
## - not from CSVs, so this validates exactly what a real EwE import
## would see.
## =================================================================
if (!file.exists(ECOPATH_WORKBOOK_PATH)) {
  stop("[06_diagnostics.R] ", ECOPATH_WORKBOOK_PATH, " doesn't exist yet - run 01_biomass.R (and ideally",
       " 02_fisheries.R/03_pbqb-traits.R too) first.")
}
wb_sheets <- openxlsx::getSheetNames(ECOPATH_WORKBOOK_PATH)
## Keep only REVIEW files written by this run: a file last written more than
## 24 h before the workbook comes from an older pipeline version (e.g. the
## EcoBase files from September) and would put stale results in the PDF.
.current_files <- function(paths) {
  paths <- paths[file.exists(paths)]
  old <- difftime(file.mtime(ECOPATH_WORKBOOK_PATH), file.mtime(paths), units = "hours") > 24
  if (any(old)) message("[06_diagnostics.R] ignoring ", sum(old), " file(s) left over from an older run: ",
                        paste(basename(paths[old]), collapse = ", "))
  paths[!old]
}

read_sheet_safe <- function(sheet_name, needed_cols) {
  if (!sheet_name %in% wb_sheets) {
    message("[06_diagnostics.R] '", sheet_name, "' not found in the workbook yet - skipping that metric",
            " (run the script that writes it first).")
    return(NULL)
  }
  dt <- as.data.table(openxlsx::read.xlsx(ECOPATH_WORKBOOK_PATH, sheet = sheet_name))
  missing <- setdiff(needed_cols, names(dt))
  if (length(missing) > 0) {
    message("[06_diagnostics.R] '", sheet_name, "' is missing expected column(s): ", paste(missing, collapse = ", "),
            " (found: ", paste(names(dt), collapse = ", "), ") - skipping that metric.")
    return(NULL)
  }
  dt[, FG_num := as.integer(FG_num)]
  dt
}

new_B    <- read_sheet_safe("Ecopath_B",    c("FG_num", "FG_name", "Biomass"))
## Ecopath_L/Ecopath_Di are wide: one column per fleet (t/km2/year) plus a
## trailing text 'Reference' column. The FG total is the row sum across
## every fleet column.
read_fleet_wide_total <- function(sheet_name, total_col) {
  dt <- read_sheet_safe(sheet_name, c("FG_num", "FG_name"))
  if (is.null(dt)) return(NULL)
  fleet_cols <- setdiff(names(dt), c("FG_num", "FG_name", "Reference"))
  if (length(fleet_cols) == 0) {
    message("[06_diagnostics.R] '", sheet_name, "' has no fleet columns - skipping that metric.")
    return(NULL)
  }
  dt[, (fleet_cols) := lapply(.SD, function(v) suppressWarnings(as.numeric(v))), .SDcols = fleet_cols]
  dt[, (total_col) := rowSums(.SD, na.rm = TRUE), .SDcols = fleet_cols]
  message("[06_diagnostics.R] '", sheet_name, "': FG total = sum across ", length(fleet_cols), " fleet column(s).")
  dt[, c("FG_num", "FG_name", total_col), with = FALSE]
}
new_L    <- read_fleet_wide_total("Ecopath_L",  "Landings_t_km2_broad")
new_Di   <- read_fleet_wide_total("Ecopath_Di", "Discard_t_km2_broad")
new_PBQB <- read_sheet_safe("Ecopath_PBQB", c("FG_num", "FG_name", "PB_FG", "QB_FG"))

new_metrics <- list()
if (!is.null(new_B))    new_metrics[["Biomass"]]  <- new_B[,    .(FG_num, FG_name, new_value = as.numeric(Biomass))]
if (!is.null(new_L))    new_metrics[["Landings"]] <- new_L[,    .(FG_num, FG_name, new_value = as.numeric(Landings_t_km2_broad))]
if (!is.null(new_Di))   new_metrics[["Discards"]] <- new_Di[,   .(FG_num, FG_name, new_value = as.numeric(Discard_t_km2_broad))]
if (!is.null(new_PBQB)) {
  new_metrics[["PB"]] <- new_PBQB[, .(FG_num, FG_name, new_value = as.numeric(PB_FG))]
  new_metrics[["QB"]] <- new_PBQB[, .(FG_num, FG_name, new_value = as.numeric(QB_FG))]
}

if (length(new_metrics) == 0) {
  stop("[06_diagnostics.R] None of Ecopath_B/Ecopath_L/Ecopath_Di/Ecopath_PBQB have the expected columns yet -",
       " nothing to validate. Run the upstream scripts first.")
}

## =================================================================
## STEP A2: read the OLD workbook's 'estimates' sheet, with flexible
## column-name resolution - this file's
## actual columns, so every alias list below is a best guess at common
## Ecopath-estimates-sheet naming, not a confirmed match. Anything not
## resolved is reported (not guessed).
## =================================================================
if (!file.exists(OLD_WMED_WORKBOOK_PATH)) {
  stop("[06_diagnostics.R] OLD_WMED_WORKBOOK_PATH ('", OLD_WMED_WORKBOOK_PATH, "') doesn't exist - check the",
       " path (it needs to be reachable from wherever this script actually runs).")
}
old_sheets <- openxlsx::getSheetNames(OLD_WMED_WORKBOOK_PATH)
if (!OLD_WMED_ESTIMATES_SHEET %in% old_sheets) {
  stop("[06_diagnostics.R] Sheet '", OLD_WMED_ESTIMATES_SHEET, "' not found in ", OLD_WMED_WORKBOOK_PATH,
       " - sheets actually present: ", paste(old_sheets, collapse = ", "),
       ". Set OLD_WMED_ESTIMATES_SHEET to the right one and re-run.")
}
old_raw <- as.data.table(openxlsx::read.xlsx(OLD_WMED_WORKBOOK_PATH, sheet = OLD_WMED_ESTIMATES_SHEET))
message("[06_diagnostics.R] Old workbook '", OLD_WMED_ESTIMATES_SHEET, "' sheet columns found: ",
        paste(names(old_raw), collapse = ", "))

old_col_aliases <- list(
  group_num = c("Group_num", "FG_num", "Group", "No", "#", "Group number"),
  group_name = c("Group name", "Group", "FG_name", "Name", "Functional group", "Functional Group"),
  ## "Biomass (t/km^2)" (the whole-model-domain density, what Ecopath_B
  ## is) is listed BEFORE "Biomass in habitat area (t/km^2)" (biomass
  ## density only within the FG's own habitat patch - a DIFFERENT,
  ## larger number whenever Hab area proportion < 1), since the WMed_
  ## EwE.xlsx "estimates" sheet has BOTH columns and domain-wide is the
  ## correct comparator against Ecopath_B.
  biomass   = c("Biomass (t/km^2)", "Biomass (t/km2)", "Biomass", "B", "Biomass in habitat area (t/km^2)"),
  pb        = c("Production / biomass (/year)", "P/B (/year)", "PB", "P/B", "Production/biomass"),
  qb        = c("Consumption / biomass (/year)", "Q/B (/year)", "QB", "Q/B", "Consumption/biomass"),
  landings  = c("Landings", "Landings (t/km2/year)", "Catch", "Catch (t/km2/year)", "Fishery Catch"),
  discards  = c("Discards", "Discards (t/km2/year)", "Discard")
)
col_num  <- resolve_col(names(old_raw), old_col_aliases$group_num)
col_name <- resolve_col(names(old_raw), old_col_aliases$group_name)
if (is.na(col_name)) {
  ## Include the actual column names read from the file directly in
  ## the error itself (not just what was tried), since a real failure
  ## here can be an invisible character (e.g. a non-breaking space) in
  ## the header that looks identical to "Group name" on the console.
  stop("[06_diagnostics.R] Could not find a group-name column in the old '", OLD_WMED_ESTIMATES_SHEET,
       "' sheet (tried: ", paste(old_col_aliases$group_name, collapse = ", "), "). Columns actually found in",
       " the file: ", paste(names(old_raw), collapse = " | "), ". If one of those looks like it should have",
       " matched (e.g. \"Group name\"), it likely contains an invisible character (non-breaking space, etc.)",
       " - run dput(names(old_raw)) on the old sheet to see it, or just add that exact string to",
       " old_col_aliases$group_name above. Cannot match FGs without a name column.")
}

## The real WMed_EwE.xlsx "estimates" sheet mixes true numeric cells
## with text cells typed using a European comma decimal (e.g. QB
## "23,2"); plain as.numeric() returns NA for those. This converts ","
## to "." before parsing - a safe, unambiguous fix for text cells. It
## does NOT fix a separate, more serious problem in the same sheet
## (see the sanity check right after old_dt below): many already-
## numeric cells appear to have LOST their decimal point entirely
## (e.g. a biomass of 322207 where the true value is likely
## 0.322207) - there's no "," left to convert and no safe way to know
## how many places to shift it back without guessing.
parse_num_eu <- function(x) suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)), fixed = TRUE)))

old_dt <- data.table(
  Old_FG_num  = if (!is.na(col_num)) suppressWarnings(as.integer(old_raw[[col_num]])) else NA_integer_,
  Old_FG_name = as.character(old_raw[[col_name]])
)
for (metric in c("biomass", "pb", "qb", "landings", "discards")) {
  col <- resolve_col(names(old_raw), old_col_aliases[[metric]])
  old_dt[[metric]] <- if (!is.na(col)) parse_num_eu(old_raw[[col]]) else NA_real_
  if (is.na(col)) message("[06_diagnostics.R] Old sheet has no recognizable '", metric, "' column - that metric",
                          " will be skipped in the comparison (tried: ", paste(old_col_aliases[[metric]], collapse = ", "), ").")
}
old_dt <- old_dt[!is.na(Old_FG_name) & trimws(Old_FG_name) != ""]
old_dt[, norm_name := normalize_name(Old_FG_name)]

## Manual correction: the "lost decimal point"
## corruption described below hit these 7 marine-mammal/seabird rows
## particularly badly (e.g. Bottlenose dolphins' biomass read as the
## whole number 322207 instead of 0.003222). The TRUE values were
## supplied directly from the original model records - not reverse-engineered from
## the corrupted cells - so they override whatever old_dt picked up
## from the raw sheet for just these 7 rows. QB is NA for "Endangered
## and pelagic seabirds" because no value was supplied for it.
old_estimates_manual_overrides <- data.table(
  Old_FG_name = c("Bottlenose dolphins", "Striped dolphins", "Short-beaked common dolphin",
                  "Fin whale", "Deep sea-cetacean feeders", "Monk seals",
                  "Endangered and pelagic seabirds"),
  biomass_override = c(0.003222, 0.007, 0.001174, 0.008638, 0.007105, 0.000021, 0.000054),
  pb_override       = c(0.067, 0.04, 0.086, 0.034, 0.069, 0.082, 0.395),
  qb_override       = c(23.2, 32.5, 31.2, 7.2, 16.9, 27.3, NA_real_)
)
old_estimates_manual_overrides[, norm_name := normalize_name(Old_FG_name)]
n_overridden <- sum(old_dt$norm_name %in% old_estimates_manual_overrides$norm_name)
if (n_overridden > 0) {
  old_dt <- merge(old_dt, old_estimates_manual_overrides[, .(norm_name, biomass_override, pb_override, qb_override)],
                  by = "norm_name", all.x = TRUE)
  old_dt[!is.na(biomass_override), biomass := biomass_override]
  old_dt[!is.na(pb_override), pb := pb_override]
  old_dt[!is.na(qb_override), qb := qb_override]
  old_dt[, c("biomass_override", "pb_override", "qb_override") := NULL]
  message("[06_diagnostics.R] Applied manually-corrected biomass/PB/QB for ", n_overridden,
          " marine-mammal/seabird row(s) in the old estimates sheet (overriding the sheet's own, likely",
          " decimal-corrupted, values) - see old_estimates_manual_overrides above for the exact figures used.")
} else {
  message("[06_diagnostics.R] Note: none of the 7 manually-corrected marine-mammal/seabird group names",
          " matched a row in this run's old estimates sheet - check old_estimates_manual_overrides' names",
          " against Old_FG_name above if that's unexpected.")
}

## Old -> new FG crosswalk: groups the 2026 FG list merged
## or renamed (sardine/anchovy juv+adult, seagrasses, algae, corals,
## bivalves+gastropods, dolphins, seabirds...). Listed in
## validation_reference_tables/old_to_new_fg_crosswalk.csv; the old
## rows are combined before matching - biomass/landings/discards summed
## (all t/km2 over the same old model area), PB/QB biomass-weighted.
## The correspondence is an ASSUMPTION (FG definitions changed) - edit
## the CSV to change it.
crosswalk_path <- file.path(VALIDATION_REFERENCE_DIR, "old_to_new_fg_crosswalk.csv")
## Two directions, both from the crosswalk CSV:
##  - many old -> one new: old rows sharing a target are combined
##    (B, landings, discards summed; P/B, Q/B B-weighted means), also
##    when an old group already carries the new FG's exact name;
##  - one old -> several new (New_FG_name "A + B", e.g. European hake ->
##    juv. + adult): a combined NEW row is built per metric (B, L, Di
##    summed; P/B, Q/B weighted by new B), FG_num = -k (synthetic).
.combine_old <- function(d) d[, .(Old_FG_num = if (.N == 1) Old_FG_num[1] else NA_integer_,
                                  Old_FG_name = paste(Old_FG_name, collapse = " + "),
                                  biomass = if (all(is.na(biomass))) NA_real_ else sum(biomass, na.rm = TRUE),
                                  pb = if (all(is.na(pb) | is.na(biomass))) NA_real_ else weighted.mean(pb, biomass, na.rm = TRUE),
                                  qb = if (all(is.na(qb) | is.na(biomass))) NA_real_ else weighted.mean(qb, biomass, na.rm = TRUE),
                                  landings = if (all(is.na(landings))) NA_real_ else sum(landings, na.rm = TRUE),
                                  discards = if (all(is.na(discards))) NA_real_ else sum(discards, na.rm = TRUE)),
                              by = norm_name]
if (file.exists(crosswalk_path)) {
  xw <- unique(fread(crosswalk_path)[, .(norm_name = normalize_name(Old_FG_name), New_FG_name = trimws(New_FG_name))])
  ## one -> several: synthetic combined new FGs
  ## " + " (spaced) joins several new FGs; a "+" inside an FG's own name
  ## (e.g. "Sparidae+") is part of the name, not a split
  .new_names <- normalize_name(unique(unlist(lapply(new_metrics, function(d) d$FG_name))))
  split_targets <- unique(xw[grepl("\\s\\+\\s", New_FG_name) & !normalize_name(New_FG_name) %in% .new_names, New_FG_name])
  for (k in seq_along(split_targets)) {
    parts <- normalize_name(trimws(strsplit(split_targets[k], "\\s\\+\\s")[[1]]))
    bw <- if (!is.null(new_metrics$Biomass)) new_metrics$Biomass[normalize_name(FG_name) %in% parts, .(FG_name, w = new_value)] else NULL
    for (m in names(new_metrics)) {
      d <- new_metrics[[m]][normalize_name(FG_name) %in% parts]
      if (nrow(d) == 0) next
      v <- if (m %in% c("PB", "QB") && !is.null(bw)) {
        dw <- merge(d, bw, by = "FG_name"); if (nrow(dw) && sum(dw$w, na.rm = TRUE) > 0) weighted.mean(dw$new_value, dw$w, na.rm = TRUE) else mean(d$new_value, na.rm = TRUE)
      } else if (all(is.na(d$new_value))) NA_real_ else sum(d$new_value, na.rm = TRUE)
      new_metrics[[m]] <- rbindlist(list(new_metrics[[m]], data.table(FG_num = -k, FG_name = split_targets[k], new_value = v)), use.names = TRUE)
    }
  }
  hit <- old_dt$norm_name %in% xw$norm_name
  if (any(hit)) {
    old_dt[hit, norm_name := normalize_name(xw$New_FG_name[match(norm_name, xw$norm_name)])]
    dup <- old_dt[, .N, by = norm_name][N > 1, norm_name]
    old_dt <- rbindlist(list(old_dt[!norm_name %in% dup], .combine_old(old_dt[norm_name %in% dup])), use.names = TRUE, fill = TRUE)
    message("[06_diagnostics.R] Old->new FG crosswalk applied to ", sum(hit), " old group(s) (", basename(crosswalk_path),
            "); combined old rows: ", paste(old_dt[grepl(" + ", Old_FG_name, fixed = TRUE), Old_FG_name], collapse = "; "),
            if (length(split_targets)) paste0("; split new FGs compared as sums: ", paste(split_targets, collapse = "; ")) else "", ".")
  }
} else {
  message("[06_diagnostics.R] No ", crosswalk_path, " - old groups split/merged differently from the 2026 FGs stay unmatched.")
}

## Sanity check for the "lost decimal point" problem described
## above - flag it loudly rather than let it silently blow up every ratio
## in STEP A4. Heuristic: a metric column where most of the NUMERIC
## (non-comma-text) values look implausibly large for that metric is very
## likely affected. This does not touch the data, it only warns.
suspect_numeric_corruption <- function(colvals, raw_colname, typical_max) {
  v <- suppressWarnings(as.numeric(colvals))
  v <- v[!is.na(v) & v != 0]
  if (length(v) < 5) return(invisible(NULL))
  frac_too_big <- mean(v > typical_max)
  if (frac_too_big > 0.5) {
    message("[06_diagnostics.R] WARNING: old sheet column '", raw_colname, "' - ", round(100 * frac_too_big),
            "% of its numeric values exceed a plausible upper bound (", typical_max, ") for this metric.",
            " This looks like the known 'missing decimal point' issue in WMed_EwE.xlsx (values typed with a",
            " comma decimal, e.g. 0,322207, that got stored as a whole number, e.g. 322207, somewhere upstream",
            " of this file) rather than a real biology signal. NOT auto-corrected here - the true decimal",
            " position isn't safely inferable per-cell. Recommend re-checking/re-exporting this column at the",
            " source before trusting comparisons against it.")
  }
}
if (!is.na(resolve_col(names(old_raw), old_col_aliases$biomass))) {
  suspect_numeric_corruption(old_raw[[resolve_col(names(old_raw), old_col_aliases$biomass)]],
                             resolve_col(names(old_raw), old_col_aliases$biomass), typical_max = 500)
}
if (!is.na(resolve_col(names(old_raw), old_col_aliases$pb))) {
  suspect_numeric_corruption(old_raw[[resolve_col(names(old_raw), old_col_aliases$pb)]],
                             resolve_col(names(old_raw), old_col_aliases$pb), typical_max = 20)
}

## =================================================================
## STEP A3: match old FG names to new FG_num/FG_name - exact
## normalized match first, then a tight fuzzy match (base R agrep) for
## whatever's left, then report anything still unmatched rather than
## guessing.
## =================================================================
new_fg_lookup <- unique(rbindlist(lapply(new_metrics, function(d) d[, .(FG_num, FG_name)])))
new_fg_lookup <- unique(new_fg_lookup)
new_fg_lookup[, norm_name := normalize_name(FG_name)]

exact_match <- merge(old_dt, new_fg_lookup[, .(FG_num, FG_name, norm_name)], by = "norm_name", all.x = TRUE)
still_unmatched <- exact_match[is.na(FG_num)]
exact_match <- exact_match[!is.na(FG_num)]

if (nrow(still_unmatched) > 0) {
  fuzzy_rows <- lapply(seq_len(nrow(still_unmatched)), function(i) {
    nm <- still_unmatched$norm_name[i]
    hit_idx <- agrep(nm, new_fg_lookup$norm_name, max.distance = VALIDATION_FUZZY_MAX_DIST, ignore.case = TRUE)
    if (length(hit_idx) == 0) return(NULL)
    ## agrep can return more than one candidate - keep only the single
    ## best (shortest edit distance isn't directly exposed by base
    ## agrep, so ties are reported, not silently picked) to avoid a
    ## many-to-one false match.
    if (length(hit_idx) > 1) {
      message("[06_diagnostics.R] '", still_unmatched$Old_FG_name[i], "' fuzzy-matched MORE than one new FG (",
              paste(new_fg_lookup$FG_name[hit_idx], collapse = " / "), ") - left UNMATCHED rather than guessing",
              " which one is right.")
      return(NULL)
    }
    cbind(still_unmatched[i], new_fg_lookup[hit_idx, .(FG_num, FG_name)])
  })
  fuzzy_matched <- rbindlist(fuzzy_rows[!vapply(fuzzy_rows, is.null, logical(1))], fill = TRUE)
  if (nrow(fuzzy_matched) > 0) {
    message("[06_diagnostics.R] ", nrow(fuzzy_matched), " old FG name(s) matched a new FG only via fuzzy matching",
            " (not an exact name match) - double-check these are really the same group:")
    print(fuzzy_matched[, .(Old_FG_name, FG_name)])
  }
  still_unmatched <- still_unmatched[!Old_FG_name %in% fuzzy_matched$Old_FG_name]
  matched_dt <- rbindlist(list(exact_match, fuzzy_matched), fill = TRUE)
} else {
  matched_dt <- exact_match
}

if (nrow(still_unmatched) > 0) {
  fwrite(still_unmatched[, .(Old_FG_name)], file.path(csv_out_dir, "old_workbook_unmatched_fg_names_REVIEW.csv"))
  message("[06_diagnostics.R] ", nrow(still_unmatched), " old FG name(s) could not be matched to any new FG at all",
          " (exact or fuzzy) - see old_workbook_unmatched_fg_names_REVIEW.csv. Common causes: the old model used",
          " a different FG breakdown entirely (e.g. one combined group split into several new ones, or vice",
          " versa), or a genuinely renamed group this fuzzy match is too conservative to catch.")
}

## =================================================================
## STEP A4: build the long comparison table and flag large deviations.
## =================================================================
comparison_rows <- list()
for (metric_name in names(new_metrics)) {
  old_col <- switch(metric_name, Biomass = "biomass", Landings = "landings", Discards = "discards",
                    PB = "pb", QB = "qb")
  if (all(is.na(matched_dt[[old_col]]))) next  # old sheet had no usable column for this metric at all
  new_dt <- new_metrics[[metric_name]]
  cmp <- merge(matched_dt[, .(Old_FG_name, FG_num, FG_name, old_value = get(old_col))],
               new_dt[, .(FG_num, new_value)], by = "FG_num", all.x = TRUE)
  cmp[, metric := metric_name]
  cmp[, ratio := new_value / old_value]
  cmp[, flag := fcase(
    is.na(old_value) & !is.na(new_value), "NEW value where old had none",
    !is.na(old_value) & old_value > 0 & is.na(new_value), "OLD value now MISSING in the new pipeline",
    !is.na(old_value) & old_value == 0 & !is.na(new_value) & new_value > 0, "Old was zero, new is nonzero",
    !is.na(ratio) & is.finite(ratio) & (ratio > VALIDATION_RATIO_HIGH | ratio < VALIDATION_RATIO_LOW), "Large deviation - review",
    default = "Within review range"
  )]
  comparison_rows[[metric_name]] <- cmp
}
comparison_dt <- rbindlist(comparison_rows, fill = TRUE)
setcolorder(comparison_dt, c("FG_num", "FG_name", "Old_FG_name", "metric", "old_value", "new_value", "ratio", "flag"))
setorder(comparison_dt, metric, -ratio, na.last = TRUE)
## Area normalisation. Ecopath B, landings and discards are
## t per km2 of EACH model's own area: the old 1995 model covers
## 846,002 km2 (EcopathModel.Area in WestMed_Ges4Seas.ewemdb, i.e. the
## whole West Med incl. the deep basin and N Africa), the new one only
## the MEDITS 10-800 m strata of the model GSAs (strata_area_by_area.csv).
## Comparing densities directly makes every old value ~5x too small, so
## the old density is also expressed on the NEW area (same total tonnes):
## old_value_on_new_area = old_value x OLD_MODEL_AREA_KM2 / NEW_MODEL_AREA_KM2.
if (!exists("OLD_MODEL_AREA_KM2")) OLD_MODEL_AREA_KM2 <- 846002
if (!exists("NEW_MODEL_AREA_KM2")) {
  ma_path <- file.path(out_dir, "biomass", "model_area_by_gsa.csv")   # A_model (MODEL_AREA_BASIS, 01_biomass.R)
  sa_path <- file.path(out_dir, "biomass", "strata_area_by_area.csv")
  NEW_MODEL_AREA_KM2 <- if (file.exists(ma_path)) sum(fread(ma_path)$area_km2, na.rm = TRUE) else
    if (file.exists(sa_path)) sum(fread(sa_path)$area_km2, na.rm = TRUE) else NA_real_
}
comparison_dt[metric %in% c("Biomass", "Landings", "Discards"),
              `:=`(old_value_on_new_area = old_value * OLD_MODEL_AREA_KM2 / NEW_MODEL_AREA_KM2,
                   old_total_t = old_value * OLD_MODEL_AREA_KM2, new_total_t = new_value * NEW_MODEL_AREA_KM2)]
comparison_dt[, ratio_same_total := new_value / old_value_on_new_area]
message("[06_diagnostics.R] Model areas: old ", format(OLD_MODEL_AREA_KM2, big.mark = ","), " km2, new ",
        format(round(NEW_MODEL_AREA_KM2), big.mark = ","), " km2 - old densities also shown on the new area",
        " (old_value_on_new_area, ratio_same_total = new / old in total tonnes).")
fwrite(comparison_dt, file.path(csv_out_dir, "comparison_with_old_westmed_estimates_REVIEW.csv"))

## Biomass-only view, FG by FG (what to look at first after 01_biomass.R)
bio_cmp <- comparison_dt[metric == "Biomass", .(FG_num, FG_name, Old_FG_name, new_B_t_km2 = new_value,
                                                 old_B_t_km2_old_area = old_value, old_B_t_km2_on_new_area = old_value_on_new_area,
                                                 new_total_t, old_total_t, ratio_same_total)]
setorder(bio_cmp, FG_num)
fwrite(bio_cmp, file.path(csv_out_dir, "biomass_vs_old_model_REVIEW.csv"))
## Side-by-side bars per FG: new pipeline B vs old model B, both in
## t/km2 of the NEW model area (old value x A_old / A_new, i.e. the same
## total tonnes), each bar labelled with its value; the ratio new/old is
## printed at the right. A second page shows both as published (each
## model's own area). Log x-axis.
.fmt_b <- function(x) ifelse(is.na(x), "", ifelse(x >= 10, sprintf("%.0f", x), ifelse(x >= 0.1, sprintf("%.2f", x), sprintf("%.2g", x))))
.bio_pair_plot <- function(old_col, title, sub) {
  d <- unique(bio_cmp[!is.na(FG_num) & FG_num > 0, .(FG_num, FG_name, new = new_B_t_km2, old = get(old_col))], by = "FG_num")[order(FG_num)]
  d <- d[!grepl("detritus|discard", FG_name, ignore.case = TRUE)]   # not living biomass
  d[, label := factor(paste0(FG_num, " ", FG_name), levels = rev(paste0(FG_num, " ", FG_name)))]
  d[, ratio := fifelse(is.finite(new / old) & old > 0, new / old, NA_real_)]
  rng <- range(c(d$new, d$old)[is.finite(c(d$new, d$old)) & c(d$new, d$old) > 0])
  x_old <- rng[2] * 30; x_new <- rng[2] * 300; x_rat <- rng[2] * 3000
  pts <- melt(d, id.vars = c("label"), measure.vars = c("old", "new"), variable.name = "model", value.name = "B")[is.finite(B) & B > 0]
  pts[, model := factor(model, levels = c("old", "new"), labels = c("Old WMed 1995 model", "New pipeline"))]
  ## Rows where new/old is outside [VALIDATION_RATIO_LOW, VALIDATION_RATIO_HIGH]
  ## (default 0.5-2) get a shaded band and a coloured, bold ratio.
  hi_lab <- paste0("new/old > ", VALIDATION_RATIO_HIGH); lo_lab <- paste0("new/old < ", VALIDATION_RATIO_LOW)
  d[, flag := fifelse(!is.na(ratio) & ratio > VALIDATION_RATIO_HIGH, hi_lab,
               fifelse(!is.na(ratio) & ratio < VALIDATION_RATIO_LOW, lo_lab, NA_character_))]
  d[, y_pos := as.numeric(label)]
  ggplot() +
    scale_y_discrete(limits = levels(d$label)) +
    geom_rect(data = d[!is.na(flag)], aes(xmin = 0, xmax = Inf, ymin = y_pos - 0.5, ymax = y_pos + 0.5, fill = flag), alpha = 0.35) +
    geom_segment(data = d[is.finite(new) & is.finite(old) & new > 0 & old > 0], aes(x = old, xend = new, y = label, yend = label), colour = "grey75", linewidth = 0.5) +
    geom_point(data = pts, aes(x = B, y = label, colour = model), size = 1.8) +
    geom_text(data = d, aes(x = x_old, y = label, label = .fmt_b(old)), size = 2.1, colour = "grey35", hjust = 1) +
    geom_text(data = d, aes(x = x_new, y = label, label = .fmt_b(new)), size = 2.1, colour = "firebrick", hjust = 1) +
    geom_text(data = d[is.na(flag)], aes(x = x_rat, y = label, label = ifelse(is.na(ratio), "", paste0("x", signif(ratio, 2)))), size = 2.1, hjust = 1) +
    geom_text(data = d[!is.na(flag)], aes(x = x_rat, y = label, label = paste0("x", signif(ratio, 2)), colour = flag), size = 2.3, hjust = 1, fontface = "bold", show.legend = FALSE) +
    annotate("text", x = c(x_old, x_new, x_rat), y = Inf, label = c("old", "new", "new/old"), vjust = -0.4, hjust = 1, size = 2.4, fontface = "bold") +
    scale_x_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver()) + coord_cartesian(clip = "off") +
    scale_colour_manual(values = setNames(c("grey40", "firebrick", "#b2182b", "#2166ac"), c("Old WMed 1995 model", "New pipeline", hi_lab, lo_lab)),
                        breaks = c("Old WMed 1995 model", "New pipeline")) +
    scale_fill_manual(values = setNames(c("#f4a582", "#92c5de"), c(hi_lab, lo_lab)), drop = FALSE, name = NULL) +
    labs(title = title, subtitle = paste0(sub, "\nShaded rows: new/old above ", VALIDATION_RATIO_HIGH, " (red) or below ", VALIDATION_RATIO_LOW,
                                          " (blue); ", sum(!is.na(d$flag)), " of ", sum(!is.na(d$ratio)), " FGs."),
         x = "Biomass (t/km2, log scale)", y = NULL, colour = NULL) +
    wm_theme(base_size = 8) + theme(legend.position = "top", plot.margin = margin(18, 8, 5, 5))
}
p_bio <- tryCatch(.bio_pair_plot("old_B_t_km2_on_new_area", "Ecopath B: new pipeline vs old WMed 1995 model (same total tonnes)",
                                 paste0("Both in t/km2 of the new model area (", format(round(NEW_MODEL_AREA_KM2), big.mark = ","),
                                        " km2); old = published value x 846,002 / new area. Right: ratio new/old.")),
                  error = function(e) { message("[06_diagnostics.R] biomass comparison plot skipped - ", conditionMessage(e)); NULL })
p_bio_pub <- tryCatch(.bio_pair_plot("old_B_t_km2_old_area", "Ecopath B as published: each model on its own area",
                                     "Old model t/km2 of 846,002 km2; new pipeline t/km2 of the new model area."),
                      error = function(e) NULL)
## The per-FG biomass figures against the 1995 model alone are no longer
## drawn: 15d_all_models_B (below) shows the same values (1995 model on the
## new area) next to the other models. The table is still written:
## biomass_vs_old_model_REVIEW.csv.

n_flagged <- comparison_dt[flag != "Within review range", .N]
message("\n[06_diagnostics.R] comparison_with_old_westmed_estimates_REVIEW.csv written: ", nrow(comparison_dt),
        " FG x metric row(s), ", n_flagged, " flagged (ratio outside ", VALIDATION_RATIO_LOW, "-",
        VALIDATION_RATIO_HIGH, "x, a value that appeared/disappeared, or a zero that became nonzero).",
        " A flag here is a REVIEW PROMPT, not proof the new value is wrong - many of the pipeline's own fixes",
        " (real literature citations, the FG_spp architecture switch, temporal-baseline corrections) are",
        " expected to move some FGs a long way from the old workbook's figure.")

p_comparison <- tryCatch({
  d <- comparison_dt[!is.na(old_value) & !is.na(new_value) & old_value > 0 & new_value > 0]
  if (nrow(d) == 0) stop("no FG x metric row has both a real old and new value to plot")
  d[, out := flag != "Within review range"]
  d[, lab := paste0(fifelse(FG_num < 0, "", paste0(FG_num, " ")), FG_name)]
  lab_layer <- if (requireNamespace("ggrepel", quietly = TRUE))
    ggrepel::geom_text_repel(aes(label = lab), size = 2, max.overlaps = 25, min.segment.length = 0, segment.size = 0.2, show.legend = FALSE, seed = 1)
    else geom_text(aes(label = lab), size = 2, vjust = -0.6, show.legend = FALSE)
  ggplot(d, aes(x = old_value, y = new_value, color = flag)) +
    geom_abline(slope = 1, intercept = 0, colour = "grey40") +
    geom_abline(slope = 1, intercept = log10(VALIDATION_RATIO_HIGH), linetype = "dashed", colour = "grey70") +
    geom_abline(slope = 1, intercept = log10(VALIDATION_RATIO_LOW), linetype = "dashed", colour = "grey70") +
    geom_point(size = 1.8, alpha = 0.85) + lab_layer +
    scale_x_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver()) + scale_y_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver()) +
    facet_wrap(~metric, scales = "free") +
    scale_color_manual(values = c("Within review range" = "grey30", "Large deviation - review" = "firebrick",
                                  "Old was zero, new is nonzero" = "darkorange")) +
    labs(title = "This model vs the 1995 Western Med model: values by FG",
         subtitle = paste0("Log scales. Line = equal values, dashed = ", VALIDATION_RATIO_HIGH, "x and ", VALIDATION_RATIO_LOW,
                           "x. Biomass is t/km2 of each model's own area (comparison_with_old_westmed_estimates_REVIEW.csv)"),
         x = "WMed 1995 model", y = "This model", color = NULL) +
    wm_theme(base_size = 8) + theme(legend.position = "bottom")
}, error = function(e) { message("[06_diagnostics.R] comparison plot skipped - ", conditionMessage(e)); NULL })
if (!is.null(p_comparison)) {
  ggsave(file.path(plot_dir, "comparison_with_old_westmed_estimates.png"), p_comparison,
         width = 10, height = 8, dpi = PLOT_DPI, bg = "white", limitsize = FALSE)
  message("[06_diagnostics.R] Saved: comparison_with_old_westmed_estimates.png (in ", plot_dir, ")")
}

## =================================================================
## STEP B: consolidate every plausibility/validation REVIEW csv this
## pipeline's other scripts already write, into one summary table -
## purely a convenience index (reads existing files, writes nothing
## new to any of them). File names/locations below are documented in
## pipeline_code_review_and_validation_findings.md /
## the EwE User Guide compliance review (project documentation). Any file not found
## yet (script hasn't run, or an older pipeline version) is listed as
## "not found" rather than causing an error - this index degrades
## gracefully the same way every other cross-script read in this
## pipeline does.
## =================================================================
known_review_files <- read_validation_reference("validation_known_review_files.csv",
                                                required_cols = c("name", "dir", "file"))
summary_rows <- lapply(seq_len(nrow(known_review_files)), function(i) {
  spec <- known_review_files[i]
  path <- file.path(out_dir, spec$dir, spec$file)
  if (!file.exists(path)) {
    return(data.table(check = spec$name, file = path, status = "not found (script hasn't run, or nothing to flag)", n_rows = NA_integer_))
  }
  n <- tryCatch(nrow(fread(path)), error = function(e) NA_integer_)
  data.table(check = spec$name, file = path,
             status = if (is.na(n)) "found but unreadable" else if (n == 0) "found, 0 rows (clean)" else paste0("found, ", n, " row(s) flagged"),
             n_rows = n)
})
validation_summary <- rbindlist(summary_rows)
fwrite(validation_summary, file.path(csv_out_dir, "validation_summary_ALL.csv"))
message("\n[06_diagnostics.R] STEP B - validation_summary_ALL.csv written (", nrow(validation_summary),
        " known checks indexed). Console summary:")
print(validation_summary[, .(check, status)])

## =================================================================
## STEP C: a compilation of plots, one per validation check - per
## project requirement: "the validation code should be a compilation of
## plots to check these validations." STEP B above already indexes every
## REVIEW csv as a row count, which is fast to scan but doesn't show
## WHERE the problem is or how bad it is - a plot does that at a glance.
## Every check below reads a file STEP B already listed (nothing new is
## computed here), builds the most informative plot that file's own
## columns support, and - together with the standalone validation PNGs
## 01-04_*.R already produce - all of it gets compiled into ONE PDF,
## `validation_plots_ALL.pdf`, so there's a single file to page through
## instead of opening every script's own plot folder in turn. Each
## check degrades independently (tryCatch, same convention as every
## other plot in this pipeline) - one broken/missing check never blocks
## the rest, and only checks that actually produced a plot make it into
## the final PDF.
## =================================================================
validation_plots <- list()

## --- helper: a simple "list of names" page for a check whose CSV has ---
## --- no natural numeric axis to plot (e.g. a bare list of unmatched ----
## --- FG names) - still a page in the compiled PDF, not a silent gap. ---
plot_text_list <- function(lines, title, subtitle = NULL, max_lines = 45) {
  if (length(lines) == 0) return(NULL)
  shown <- if (length(lines) > max_lines) c(lines[seq_len(max_lines)], paste0("... and ", length(lines) - max_lines, " more (see the REVIEW csv)")) else lines
  ## each item wrapped to the page width (about 110 characters at 10 x 7 in), a
  ## blank line between items; plain font, so it reads like the rest of the figures
  wrapped <- vapply(shown, function(l) paste(strwrap(l, 110, exdent = 4), collapse = "\n"), "", USE.NAMES = FALSE)
  n_lines <- vapply(strsplit(wrapped, "\n", fixed = TRUE), length, 1L)
  y <- rev(cumsum(rev(n_lines + 0.6)))
  ggplot() +
    annotate("text", x = 0, y = y, label = wrapped, hjust = 0, vjust = 1, size = 3.2, lineheight = 0.95) +
    scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + scale_y_continuous(limits = c(0, max(y) + 0.5), expand = c(0, 0)) +
    labs(title = title, subtitle = subtitle) +
    theme_void(base_size = 10) +
    theme(plot.title = element_text(hjust = 0), plot.subtitle = element_text(hjust = 0, colour = "grey40"),
          plot.margin = margin(8, 8, 8, 8))
}

## 1) PB/QB plausibility - richer than the pre-existing PQ_ratio_by_fg.png
## (that one only ever covered QB_FG > 0 rows; this reads the newer
## plausibility_flag_REVIEW.csv, which also covers the genuinely
## IMPOSSIBLE cases - QB_FG <= PB_FG, or either <= 0 - that the older
## plot silently excluded).
validation_plots[["02_pbqb_plausibility"]] <- tryCatch({
  p <- fread(file.path(out_dir, "pbqb-traits", "plausibility_flag_REVIEW.csv"))
  d <- p[!is.na(PB_FG) & !is.na(QB_FG) & PB_FG > 0 & QB_FG > 0]
  if (nrow(d) == 0) stop("no FG has both a positive PB_FG and QB_FG to plot")
  .num <- intersect(c("FG_num", "FG"), names(d))[1]                 # the FG number column is 'FG' in this file
  d[, lab := if ("FG_name" %in% names(d)) paste(if (!is.na(.num)) get(.num) else "", FG_name) else if (!is.na(.num)) as.character(get(.num)) else ""]
  d[, lab := trimws(lab)]
  .lab_layer <- if (requireNamespace("ggrepel", quietly = TRUE))
    ggrepel::geom_text_repel(aes(label = lab), size = 2.1, max.overlaps = Inf, min.segment.length = 0, segment.size = 0.2,
                             segment.colour = "grey60", show.legend = FALSE, seed = 1)
  else geom_text(aes(label = lab), size = 2.1, vjust = -0.7, show.legend = FALSE)
  ggplot(d, aes(x = PB_FG, y = QB_FG, color = plausibility_flag)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +           # QB = PB (P/Q = 1, the impossible boundary)
    ## On log axes geom_abline works in log10 units: QB = PB / k is
    ## log10(QB) = log10(PB) + log10(1/k), i.e. slope 1, intercept log10(1/k).
    ## (Until 2026-11-03 these were slope 1/k, intercept 0: wrong lines.)
    geom_abline(slope = 1, intercept = log10(1/0.05), linetype = "dotted", colour = "grey60") +   # P/Q = 0.05 (bottom of typical band)
    geom_abline(slope = 1, intercept = log10(1/0.3), linetype = "dotted", colour = "grey60") +    # P/Q = 0.3 (top of typical band)
    geom_point(size = 2, alpha = 0.8) + .lab_layer +
    scale_x_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver()) + scale_y_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver()) +
    scale_color_manual(values = c("Plausible" = "grey30", "Outside typical 0.05-0.3 P/Q range - review" = "darkorange",
                                  "IMPOSSIBLE (PB_FG <= 0)" = "firebrick", "IMPOSSIBLE (QB_FG <= 0)" = "firebrick",
                                  "IMPOSSIBLE (QB_FG <= PB_FG, i.e. P/Q >= 1 - a group cannot out-produce what it eats)" = "firebrick")) +
    labs(title = "PB/QB plausibility by functional group", subtitle = "Dashed = QB=PB (impossible boundary); dotted = typical 0.05-0.3 P/Q band",
         x = "PB_FG (log scale)", y = "QB_FG (log scale)", color = NULL) +
    wm_theme(base_size = 9) + theme(legend.position = "bottom", legend.text = element_text(size = 6))
}, error = function(e) { message("[06_diagnostics.R plot] PB/QB plausibility skipped - ", conditionMessage(e)); NULL })

## 2) Diet matrix column sum (should be 1 for every predator FG).
validation_plots[["03_diet_column_sum"]] <- tryCatch({
  .p <- file.path(out_dir, "diet", "diet_matrix_column_sum_REVIEW.csv")
  if (!file.exists(.p)) stop("no predator FG flagged (file not written)")
  d <- fread(file = .p)
  if (nrow(d) == 0) stop("no predator FG flagged")
  d <- d[order(total)]
  d[, predator_fg := factor(predator_fg, levels = predator_fg)]
  ggplot(d, aes(x = total, y = predator_fg)) +
    geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
    geom_point(size = 2, colour = "firebrick") +
    labs(title = "Diet matrix columns NOT summing to 1", subtitle = "Every predator FG's diet column should sum to 1 (EwE's own 'Sum to one' convention) - dashed line = 1",
         x = "Column sum", y = NULL) +
    wm_theme(base_size = 9)
}, error = function(e) { message("[06_diagnostics.R plot] diet column sum skipped - ", conditionMessage(e)); NULL })

## 3) Diet cannibalism (self-prey fraction should stay under ~0.1).
validation_plots[["04_diet_cannibalism"]] <- tryCatch({
  d <- fread(file.path(out_dir, "diet", "diet_cannibalism_REVIEW.csv"))
  if (nrow(d) == 0) stop("no FG flagged")
  d <- d[order(weight)]
  d[, predator_fg := factor(predator_fg, levels = predator_fg)]
  ggplot(d, aes(x = weight, y = predator_fg)) +
    geom_vline(xintercept = 0.1, linetype = "dashed", colour = "grey50") +
    geom_col(fill = "firebrick", width = 0.6) +
    labs(title = "Cannibalism (self-prey) fraction above the ~0.1 guideline", subtitle = "EwE User Guide: avoid a group's own diet fraction of itself going much above 0.1",
         x = "Self-prey fraction of diet", y = NULL) +
    wm_theme(base_size = 9)
}, error = function(e) { message("[06_diagnostics.R plot] diet cannibalism skipped - ", conditionMessage(e)); NULL })

## 4) EcoBase biomass EVALUATION (reference only, per the project
## owner - "ecobase biomass should be evaluated but it shouldnt be
## incorporated in the Ecopath_B" - so this is not an accepted-vs-
## rejected fallback plot, just every candidate EcoBase found,
## plausible or not, clearly labeled as reference material rather
## than applied values). Combines both the general missing-biomass
## evaluation and the primary-producer/plankton one into one page.
validation_plots[["05_ecobase_fallback_plausibility"]] <- tryCatch({
  gen_path <- file.path(out_dir, "biomass", "ecobase_biomass_evaluation_NOT_INCORPORATED.csv")
  pp_path  <- file.path(out_dir, "biomass", "ecobase_biomass_evaluation_primary_producers_NOT_INCORPORATED.csv")
  gen <- if (length(.current_files(gen_path))) fread(gen_path)[, .(FG_num = as.character(FG_num), Biomass_t_km2,
                                                        plausible = as.character(plausible))] else NULL
  pp  <- if (length(.current_files(pp_path)))  fread(pp_path)[, .(FG_num = Group, Biomass_t_km2 = Biomass_t, plausible = NA_character_)] else NULL
  d <- rbindlist(list(gen, pp), fill = TRUE)
  if (is.null(d) || nrow(d) == 0) stop("no EcoBase evaluation candidates in either file")
  d[, plausible := fifelse(is.na(plausible) | plausible == "NA", "Not checked", plausible)]
  d[, FG_num := factor(FG_num, levels = FG_num[order(Biomass_t_km2)])]
  ggplot(d, aes(x = Biomass_t_km2, y = FG_num, colour = plausible)) +
    geom_point(size = 2) +
    scale_x_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver()) +
    scale_color_manual(values = c("TRUE" = "grey30", "FALSE" = "firebrick", "Not checked" = "steelblue")) +
    labs(title = "EcoBase biomass evaluation - reference only, NOT incorporated into Ecopath_B",
         subtitle = "EcoBase is evaluated for context but never applied to Ecopath_B - a human decides whether to add a real cited row",
         x = "EcoBase candidate Biomass_t_km2 (log scale)", y = "FG_num / Group", color = "Plausible vs. known densities") +
    wm_theme(base_size = 9) + theme(legend.position = "bottom")
}, error = function(e) { message("[06_diagnostics.R plot] EcoBase evaluation skipped - ", conditionMessage(e)); NULL })

## 5) How much of each FG's total biomass rides on an even-split
## (no real per-species measurement) species-level assumption.
validation_plots[["06_species_even_split_biomass_at_risk"]] <- tryCatch({
  d <- fread(file.path(out_dir, "biomass", "fg_species_biomass_needs_review.csv"))
  if (nrow(d) == 0) stop("no FG on an even split")
  d <- d[order(-FG_total_Biomass_t_km2)][seq_len(min(.N, 20))]
  d[, FG_label := paste0(FG_num, " - ", FG_name)]
  d[, FG_label := factor(FG_label, levels = rev(FG_label))]
  ggplot(d, aes(x = FG_total_Biomass_t_km2, y = FG_label, fill = n_species)) +
    geom_col() +
    scale_fill_gradient(low = "grey70", high = "firebrick") +
    labs(title = "FG biomass riding on an even-split species assumption (top 20 by biomass)",
         subtitle = "No real per-species density/literature measurement exists for these species within their FG",
         x = "FG total Biomass_t_km2", y = NULL, fill = "n species") +
    wm_theme(base_size = 9)
}, error = function(e) { message("[06_diagnostics.R plot] species even-split skipped - ", conditionMessage(e)); NULL })

## 5b) EcoBase-sourced rows excluded from a manual-cited biomass CSV -
## any row someone (or an older pipeline version) put into
## marine_megafauna_biomass.csv / primary_producer_plankton_biomass.csv /
## benthic_habitat_biomass_literature.csv with an EcoBase citation gets
## pulled out by 01b_biomass_unsurveyed.R's load_manual_cited_biomass_group()
## rather than incorporated into Ecopath_B (EcoBase is reference-only) -
## text-list page since these need a real citation added by hand, not a plot.
validation_plots[["05b_ecobase_sourced_rows_excluded"]] <- tryCatch({
  files <- .current_files(Sys.glob(file.path(out_dir, "biomass", "*_ecobase_sourced_rows_EXCLUDED_REVIEW.csv")))
  if (length(files) == 0) stop("no *_ecobase_sourced_rows_EXCLUDED_REVIEW.csv files found")
  d <- rbindlist(lapply(files, function(f) { x <- fread(f); x[, source_file := basename(f)]; x }), fill = TRUE)
  if (nrow(d) == 0) stop("all *_ecobase_sourced_rows_EXCLUDED_REVIEW.csv files were empty")
  lines <- paste0(d$Group, " (", d$Year, ", from ", d$source_file, "): ", d$Source_citation)
  plot_text_list(lines, "EcoBase-sourced row(s) excluded from Ecopath_B - need a real citation",
                 "These carried an EcoBase citation in a manual-cited biomass CSV and were pulled out rather than incorporated - EcoBase is reference-only in this pipeline")
}, error = function(e) { message("[06_diagnostics.R plot] ecobase-sourced rows excluded skipped - ", conditionMessage(e)); NULL })

## 6) Temporal-baseline mismatches (any manual-cited CSV with a
## Collection_year column differing from the Ecopath target Year) -
## every temporal_mismatch_REVIEW_*.csv this run produced, combined.
validation_plots[["07_temporal_mismatch"]] <- tryCatch({
  files <- .current_files(Sys.glob(file.path(out_dir, "biomass", "temporal_mismatch_REVIEW_*.csv")))
  if (length(files) == 0) stop("no temporal_mismatch_REVIEW_*.csv files found")
  d <- rbindlist(lapply(files, function(f) { x <- fread(f)
    x[, source_file := gsub("_", " ", sub("\\.csv$", "", sub("^temporal_mismatch_REVIEW_", "", basename(f))))]; x }), fill = TRUE)   # "Marine megafauna biomass", not the file name
  if (nrow(d) == 0) stop("all temporal_mismatch_REVIEW_*.csv files were empty")
  ## One bar per Group x file: several Years of the same Group gave
  ## duplicated labels ("factor level [3] is duplicated") - keep the
  ## largest gap per label.
  d[, label := paste0(Group, " (", sub(" biomass$", "", source_file), ")")]
  d <- d[order(-abs(gap_years))][!duplicated(label)][seq_len(min(.N, 25))]
  d[, label := factor(label, levels = rev(label))]
  ggplot(d, aes(x = gap_years, y = label, fill = source_file)) +
    geom_col() +
    geom_vline(xintercept = 0, colour = "grey50") +
    labs(title = "Temporal-baseline mismatch: how far each measurement is from the Ecopath target year",
         subtitle = "Positive = measured AFTER the Ecopath baseline year; flagged, not numerically corrected",
         x = "Gap (years)", y = NULL, fill = "Source", caption = "Tables: biomass/temporal_mismatch_REVIEW_*.csv") +
    wm_theme(base_size = 9) + theme(legend.position = "bottom")
}, error = function(e) { message("[06_diagnostics.R plot] temporal mismatch skipped - ", conditionMessage(e)); NULL })

## 7) Fleet-level landings coverage - which FGs get most of their
## landings from the "Target countries - fleet not resolved" residual
## rather than a named 6-country fleet.
validation_plots[["08_fleet_coverage"]] <- tryCatch({
  d <- fread(file.path(out_dir, "fisheries", "ecopath_L_fg_coverage_check.csv"))
  d <- d[Landings_t_broad > 0][order(named_fleet_share)][seq_len(min(.N, 25))]
  if (nrow(d) == 0) stop("no FG with nonzero landings")
  d[, FG_label := paste0(FG_num, " - ", FG_name)]
  d[, FG_label := factor(FG_label, levels = rev(FG_label))]
  ggplot(d, aes(x = named_fleet_share, y = FG_label, fill = mostly_other_countries)) +
    geom_col() +
    geom_vline(xintercept = 0.5, linetype = "dashed", colour = "grey50") +
    scale_fill_manual(values = c(`TRUE` = "firebrick", `FALSE` = "grey30")) +
    labs(title = "Named 6-country fleet share of total landings (25 lowest-coverage FGs)",
         subtitle = "The rest is shared among the EwE fleets by their catch of the same FG (fisheries/fleet_not_resolved_shared_REVIEW.csv)",
         x = "Named-fleet share", y = NULL, fill = "< 50% named") +
    wm_theme(base_size = 9) + theme(legend.position = "bottom")
}, error = function(e) { message("[06_diagnostics.R plot] fleet coverage skipped - ", conditionMessage(e)); NULL })

## 8) FG(s) with no Ecopath_B biomass at all, and old-workbook FG names
## that couldn't be matched - simple text-list pages (no numeric axis to
## plot, but still a page, not a silent gap).
validation_plots[["09_fg_missing_ecopath_b"]] <- tryCatch({
  d <- fread(file.path(out_dir, "biomass", "fg_missing_ecopath_B_REVIEW.csv"))
  if (nrow(d) == 0) stop("no FG missing Ecopath_B")
  plot_text_list(paste0(d$FG_num, " - ", d$FG_name), "FG(s) with NO Ecopath_B biomass at all",
                 "Every biomass source (survey, stock assessment, EcoBase, manual-cited literature) came back empty for these")
}, error = function(e) { message("[06_diagnostics.R plot] fg_missing_ecopath_B skipped - ", conditionMessage(e)); NULL })

validation_plots[["10_old_workbook_unmatched_names"]] <- tryCatch({
  path <- file.path(csv_out_dir, "old_workbook_unmatched_fg_names_REVIEW.csv")
  d <- fread(path)
  if (nrow(d) == 0) stop("every old FG name matched")
  plot_text_list(d$Old_FG_name, "Old-workbook FG names that couldn't be matched to any new FG",
                 "Neither an exact nor a fuzzy name match - check for a renamed or split/merged group")
}, error = function(e) { message("[06_diagnostics.R plot] old-workbook unmatched names skipped - ", conditionMessage(e)); NULL })

## Per project decision ("i am missing a plot with other validation like
## the biomass of FG relative to old model"): p_comparison (now
## "01_old_vs_new_comparison") plots every metric together as an old-vs-
## new scatter, faceted by metric - useful for spotting outliers overall,
## but it doesn't answer "how does THIS FG's biomass compare to the old
## model" at a glance, since FG identity isn't readable off a scatter
## with ~90 overlapping points. This is a dedicated per-FG view for
## Biomass specifically: one horizontal bar per FG, the new/old ratio on
## a log axis, a reference line at ratio = 1 (no change), colored by the
## same flag as comparison_with_old_westmed_estimates_REVIEW.csv, sorted
## by ratio so the biggest increases and decreases are at the ends.
## 11) Total zooplankton field check and salp upper bound.
## Field reference: Fernandez de Puelles, Gaza, Cabanellas-Reboredo &
## O'Brien 2023, Water 15(24):4267 (doi:10.3390/w15244267) - RADMED,
## 23 stations Alboran-Balearic Sea, 2007-2017, Bongo 250 um, daytime
## oblique tows 0-100 m: total zooplankton 2-17 mg DM/m3, mean ~10
## (Sects. 3.5 and 4). No biomass per taxonomic group is given; salps
## are 0.3-1.1 % of abundance (Table 2) and the authors warn the nets
## count salps and small jellyfish poorly. Data are confidential.
##  z_eff  = sum_k A_k min(zmid_k, 100) / sum_k A_k   (water column sampled,
##           zmid_k = stratum mid-depth, strata_area_by_area.csv)
##  B_tot  = DM x z_eff / DW:WW / 1000          (t WW/km2 of model area)
##  DW:WW  = ZOOP_DW_TO_WW, mixed mesozooplankton - ASSUMPTION (0.1-0.2
##           sensitivity, no cited value for this data set)
##  Salp bound: B_salp <= DM x z_eff / 0.0804 / 1000; 0.0804 = salp DW:WW
##           (Thalia democratica, AmP / Add-my-Pet collection, entry
##           Thalia_democratica). Salps keep no Ecopath_B (estimated from
##           EE); this bound is a check on Ecopath's estimate.
## Compared with: Ecopath_B of FG 68 Jellyfish, 69 Salps, 71 Macro
## zooplankton, 72 Meso and micro zooplankton (the field net retains
## > 250 um, so microzooplankton is partly outside it - FLAGGED).
if (!exists("ZOOP_DW_TO_WW")) ZOOP_DW_TO_WW <- c(low = 0.1, mid = 0.15, high = 0.2)
ZOOP_FIELD_DM_MG_M3 <- c(min = 2, mean = 10, max = 17)
validation_plots[["11_zooplankton_total_field_check"]] <- tryCatch({
  if (is.null(new_B)) stop("no Ecopath_B")
  sa <- fread(file.path(out_dir, "biomass", "strata_area_by_area.csv"))
  z_eff <- sum(sa$area_km2 * pmin((sa$Depth_min_m + sa$Depth_max_m) / 2, 100)) / sum(sa$area_km2)
  b_field <- function(dm, dwww) dm * z_eff / dwww / 1000
  zoop_fg <- c(68L, 69L, 71L, 72L)
  mb <- new_B[FG_num %in% zoop_fg, .(FG_num, FG_name, Biomass = suppressWarnings(as.numeric(Biomass)))]
  model_total <- sum(mb$Biomass, na.rm = TRUE)
  chk <- data.table(
    quantity = c("Field total, mean DM (DW:WW 0.15)", "Field total, range low (2 mg, DW:WW 0.2)", "Field total, range high (17 mg, DW:WW 0.1)",
                 "Model zooplankton FGs 68+69+71+72 (Ecopath_B)", "Salp upper bound (mean DM, salp DW:WW 0.0804)"),
    t_km2 = c(b_field(ZOOP_FIELD_DM_MG_M3["mean"], ZOOP_DW_TO_WW["mid"]), b_field(ZOOP_FIELD_DM_MG_M3["min"], ZOOP_DW_TO_WW["high"]),
              b_field(ZOOP_FIELD_DM_MG_M3["max"], ZOOP_DW_TO_WW["low"]), model_total, b_field(ZOOP_FIELD_DM_MG_M3["mean"], 0.0804)),
    note = c(rep("Fernandez de Puelles et al. 2023, Water 15:4267; DW:WW = ASSUMPTION", 3),
             paste0("FGs with B: ", paste(paste0(mb$FG_num, "=", signif(mb$Biomass, 3)), collapse = ", "), " (NA = estimated by Ecopath)"),
             "Check Ecopath's estimated salp B stays below this"))
  chk[, z_eff_m := z_eff]
  fwrite(chk, file.path(csv_out_dir, "zooplankton_total_field_check_REVIEW.csv"))
  message("[06_diagnostics.R] Zooplankton field check (z_eff = ", round(z_eff), " m): field ", signif(chk$t_km2[2], 2), "-",
          signif(chk$t_km2[3], 2), " t/km2 (mean ", signif(chk$t_km2[1], 2), "); model FGs 68+69+71+72 = ", signif(model_total, 3),
          " t/km2; salp upper bound ", signif(chk$t_km2[5], 3), " t/km2.")
  ggplot(chk[c(1, 4, 5)], aes(x = t_km2, y = quantity)) +
    annotate("rect", xmin = chk$t_km2[2], xmax = chk$t_km2[3], ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "steelblue") +
    geom_point(size = 3) +
    labs(title = "Total zooplankton: model vs field (Fernandez de Puelles et al. 2023)",
         subtitle = paste0("Shaded = field range 2-17 mg DM/m3 over z_eff = ", round(z_eff), " m, DW:WW 0.1-0.2 (ASSUMPTION)"),
         x = "t WW/km2 of model area", y = NULL) +
    wm_theme(base_size = 9)
}, error = function(e) { message("[06_diagnostics.R plot] zooplankton field check skipped - ", conditionMessage(e)); NULL })

## 11b) Phytoplankton B and P/B: every source side by side.
##  - Ecopath inputs now in the workbook (Ecopath_B, Ecopath_PBQB; B from
##    the ISIMIP COBALT section of 01b, P/B from EcoBase)
##  - ISIMIP3a GFDL-MOM6-COBALT2, 1995 (01b; B only)
##  - Copernicus Marine (05_environment.R): MedBFM, before 1999 PISCES
##    scaled to MedBFM; B 1995, P/B = NPP 1994-1995 / B 1995
##  - old WMed 1995 model (WMed_EwE.xlsx), as published (t/km2 of its
##    own area: phytoplankton is a density, so no area rescaling)
##  Time series: total phytoplankton B per year, ISIMIP vs Copernicus.
##  All B in t WW/km2 (C:WW 1:9 in both model sources).
validation_plots[["11b_phytoplankton_sources"]] <- tryCatch({
  phy_fg <- if (!is.null(new_B)) new_B[grepl("phytoplankton", FG_name, ignore.case = TRUE), .(FG_num, FG_name)] else data.table()
  if (!nrow(phy_fg)) stop("no phytoplankton FG in Ecopath_B")
  phy_fg[, group := fifelse(grepl("large", FG_name, ignore.case = TRUE), "Large", fifelse(grepl("small", FG_name, ignore.case = TRUE), "Small", FG_name))]
  rows <- list()
  ## Ecopath inputs now
  bb <- new_B[FG_num %in% phy_fg$FG_num, .(FG_num, B = suppressWarnings(as.numeric(Biomass)))]
  pp <- if (!is.null(new_PBQB)) new_PBQB[FG_num %in% phy_fg$FG_num, .(FG_num, PB = suppressWarnings(as.numeric(PB_FG)))] else data.table(FG_num = integer(), PB = numeric())
  rows$now <- merge(merge(phy_fg, bb, by = "FG_num", all.x = TRUE), pp, by = "FG_num", all.x = TRUE)[, source := "Ecopath now (B ISIMIP, P/B EcoBase)"]
  ## ISIMIP 1995
  isi_f <- file.path(out_dir, "biomass", "isimip3a_cobalt2_plankton_detritus_timeseries_wholegsa.csv")
  isi <- if (file.exists(isi_f)) fread(isi_f) else NULL
  if (!is.null(isi)) {
    i95 <- isi[Year == 1995 & grepl("Phytoplankton", TargetGroup)]
    rows$isimip <- data.table(group = sub("Phytoplankton", "", i95$TargetGroup), B = i95$Biomass_t_km2, PB = NA_real_,
                              source = "ISIMIP COBALT2, 1995")
  }
  ## Copernicus (05_environment.R)
  env_f <- file.path(out_dir, "environment", "ecopath_phytoplankton_B_PB.csv")
  env <- if (file.exists(env_f)) fread(env_f) else NULL
  if (!is.null(env)) rows$env <- data.table(group = sub("Phytoplankton", "", env$TargetGroup), B = env$Biomass_t_km2, PB = env$PB,
                                            source = paste0("Copernicus (B ", env$B_year[1], ", P/B ", env$PB_npp_years[1], ")"))
  else message("[06_diagnostics.R] Phytoplankton sources: no environment/ecopath_phytoplankton_B_PB.csv yet - run 05_environment.R to add Copernicus.")
  ## old 1995 model
  if (exists("comparison_dt") && nrow(comparison_dt)) {
    old <- comparison_dt[FG_num %in% phy_fg$FG_num & metric %in% c("Biomass", "PB"), .(FG_num, metric, old_value)]
    if (nrow(old)) {
      old <- dcast(old, FG_num ~ metric, value.var = "old_value", fun.aggregate = function(x) x[1])
      if (!"PB" %in% names(old)) old[, PB := NA_real_]
      if (!"Biomass" %in% names(old)) old[, Biomass := NA_real_]
      rows$old <- merge(phy_fg, old, by = "FG_num")[, .(group, B = Biomass, PB, source = "Old 1995 model")]
    }
  }
  cmp <- rbindlist(lapply(rows, function(x) x[, .(source, group, B, PB)]), fill = TRUE)
  cmp <- rbind(cmp, cmp[, .(group = "Total", B = if (all(is.na(B))) NA_real_ else sum(B, na.rm = TRUE),
                            PB = if (all(is.na(PB) | is.na(B))) NA_real_ else sum(PB * B, na.rm = TRUE) / sum(B[!is.na(PB)], na.rm = TRUE)),
                        by = source])
  cmp[, P_t_km2_yr := B * PB]
  fwrite(cmp, file.path(csv_out_dir, "phytoplankton_sources_REVIEW.csv"))
  message("[06_diagnostics.R] Phytoplankton sources (total B t/km2 | P/B): ",
          paste(cmp[group == "Total", sprintf("%s %s | %s", source, signif(B, 3), signif(PB, 3))], collapse = "; "))
  cmp[, group := factor(group, levels = c("Large", "Small", "Total"))]
  p_b <- ggplot(cmp[is.finite(B)], aes(x = B, y = source, colour = group)) +
    geom_point(size = 3, position = position_dodge(width = 0.5)) +
    labs(title = "Phytoplankton B by source", x = "B (t WW/km2)", y = NULL, colour = NULL) +
    wm_theme(base_size = 10) + theme(legend.position = "top")
  p_pb <- ggplot(cmp[is.finite(PB)], aes(x = PB, y = source, colour = group)) +
    geom_point(size = 3, position = position_dodge(width = 0.5)) +
    labs(title = "Phytoplankton P/B by source", x = "P/B (yr-1)", y = NULL, colour = NULL) +
    wm_theme(base_size = 10) + theme(legend.position = "none")
  ## annual total B: ISIMIP vs Copernicus
  ts <- list()
  if (!is.null(isi)) ts$isi <- isi[grepl("Phytoplankton", TargetGroup), .(B = sum(Biomass_t_km2)), by = .(year = Year)][, source := "ISIMIP3a COBALT2"]
  ann_f <- file.path(out_dir, "environment", "environment_timeseries_annual.csv")
  if (file.exists(ann_f)) {
    ann <- fread(ann_f)[variable == "phyto_c"]
    c2ww <- if (exists("PHYTO_C_TO_WW")) PHYTO_C_TO_WW else 9
    ts$env <- ann[, .(year, B = value * c2ww, source = fifelse(grepl("PISCES", source), "Copernicus (PISCES scaled to MedBFM)", "Copernicus MedBFM"))]
  }
  ts <- rbindlist(ts, fill = TRUE)
  p_ts <- if (nrow(ts)) ggplot(ts, aes(x = year, y = B, colour = source)) + geom_line() + geom_point(size = 1.2) +
    labs(title = "Total phytoplankton B per year", x = NULL, y = "B (t WW/km2)", colour = NULL) +
    wm_theme(base_size = 10) + theme(legend.position = "bottom") + guides(colour = guide_legend(ncol = 1)) else NULL
  p <- (p_b / p_pb) | p_ts
  if (!is.null(p_ts)) p <- p + patchwork::plot_layout(widths = c(1.2, 1))
  if (is.null(p_ts)) p <- p_b / p_pb
  p + patchwork::plot_annotation(title = "Phytoplankton: Ecopath inputs vs ISIMIP, Copernicus and the old 1995 model",
                                 subtitle = paste0("Copernicus (05_environment.R): MedBFM 0-200 m; before 1999 PISCES scaled to MedBFM month by month.\n",
                                                   "Large/Small from satellite size classes, same P/B for both. B in t WW/km2 (C:WW 1:9)."))
}, error = function(e) { message("[06_diagnostics.R plot] phytoplankton sources skipped - ", conditionMessage(e)); NULL })

## 12) Ecosim time series: new Ecosim_ts vs the old model's "timeseries"
## sheet (WMed_EwE.xlsx). Series are matched by target FG (old names
## through old_to_new_fg_crosswalk.csv, else exact name) and by kind
## (biomass: old "Biomass", new B_; catch: old "Catch", new L_). Both are
## compared as relative trends over the overlapping years:
##   I_t = X_t / mean(X over the overlap years with both values)
## so units and model areas cancel. r = Pearson correlation of I_new and
## I_old (n >= 5 common years). Output: ecosim_ts_vs_old_model_REVIEW.csv
## and one faceted plot per kind.
.read_ts_sheet <- function(path, sheet) {
  t <- suppressMessages(as.data.table(readxl::read_excel(path, sheet = sheet, col_names = FALSE, .name_repair = "minimal")))
  setnames(t, paste0("c", seq_len(ncol(t))))
  lab <- trimws(as.character(t$c1))
  r_type <- match("Type", lab); r_tgt <- match("Target", lab)
  yrs <- suppressWarnings(as.numeric(lab)); r_yr <- which(!is.na(yrs) & yrs > 1900 & yrs < 2100)
  if (is.na(r_type) || is.na(r_tgt) || !length(r_yr)) stop("unexpected layout in sheet ", sheet)
  rbindlist(lapply(names(t)[-1], function(cc) {
    v <- suppressWarnings(as.numeric(gsub(",", ".", as.character(t[[cc]][r_yr]))))
    data.table(type = as.character(t[[cc]][r_type]), target = as.character(t[[cc]][r_tgt]), Year = yrs[r_yr], value = v)
  }))
}
.ts_kind <- function(type) fcase(grepl("^Biomass", type, ignore.case = TRUE), "Biomass",
                                 grepl("^Catch|^Landing", type, ignore.case = TRUE), "Catch", default = NA_character_)
.ts_fg <- function(target) trimws(sub("^\\s*[0-9]+\\s*:\\s*", "", target))
ecosim_ts_cmp <- tryCatch({
  if (!exists("OLD_WMED_WORKBOOK_PATH") || !file.exists(OLD_WMED_WORKBOOK_PATH)) stop("old WMed_EwE.xlsx not found")
  if (!"timeseries" %in% readxl::excel_sheets(OLD_WMED_WORKBOOK_PATH)) stop("old workbook has no 'timeseries' sheet")
  if (!"Ecosim_ts" %in% wb_sheets) stop("new workbook has no Ecosim_ts sheet")
  old_ts <- .read_ts_sheet(OLD_WMED_WORKBOOK_PATH, "timeseries")[, `:=`(kind = .ts_kind(type), fg = .ts_fg(target))][!is.na(kind)]
  new_ts <- .read_ts_sheet(ECOPATH_WORKBOOK_PATH, "Ecosim_ts")[, `:=`(kind = .ts_kind(type), fg = .ts_fg(target))][!is.na(kind)]
  ## old FG name -> new FG name (crosswalk where available)
  old_ts[, norm := normalize_name(fg)]
  if (exists("xw") && nrow(xw)) old_ts <- merge(old_ts, xw, by.x = "norm", by.y = "norm_name", all.x = TRUE) else old_ts[, New_FG_name := NA_character_]
  old_ts[is.na(New_FG_name), New_FG_name := fg]
  ## several old series on one new FG (e.g. sardine juv + adult): the old
  ## series are relative indices, so they are averaged, not summed
  old_ts <- old_ts[, .(old = if (all(is.na(value))) NA_real_ else mean(value, na.rm = TRUE)), by = .(kind, fg_new = normalize_name(New_FG_name), Year)]
  new_ts <- new_ts[, .(new = if (all(is.na(value))) NA_real_ else sum(value, na.rm = TRUE)), by = .(kind, fg_new = normalize_name(fg), FG_label = fg, Year)]
  m <- merge(new_ts, old_ts, by = c("kind", "fg_new", "Year"))
  m <- m[!is.na(new) & !is.na(old) & new > 0 & old > 0]
  m[, `:=`(I_new = new / mean(new), I_old = old / mean(old), n_years = .N), by = .(kind, fg_new)]
  m <- m[n_years >= 5]
  if (!nrow(m)) stop("no FG has >= 5 overlapping years in both series")
  summ <- m[, .(FG = FG_label[1], n_years = .N, years = paste(range(Year), collapse = "-"),
                r = suppressWarnings(cor(I_new, I_old)),
                trend_new_pct_yr = 100 * coef(lm(log(I_new) ~ Year))[2], trend_old_pct_yr = 100 * coef(lm(log(I_old) ~ Year))[2]),
            by = .(kind, fg_new)]
  summ[, flag := fifelse(is.na(r) | r < 0, "opposite or no common trend - review", fifelse(r < 0.5, "weak agreement", "agrees"))]
  fwrite(summ[order(kind, r)], file.path(csv_out_dir, "ecosim_ts_vs_old_model_REVIEW.csv"))
  message("[06_diagnostics.R] Ecosim_ts vs old model: ", summ[kind == "Biomass", .N], " biomass and ", summ[kind == "Catch", .N],
          " catch series compared (>= 5 common years); r < 0 for ", summ[r < 0, .N], " of them - see ecosim_ts_vs_old_model_REVIEW.csv.")
  list(m = m, summ = summ)
}, error = function(e) { message("[06_diagnostics.R] Ecosim_ts vs old model skipped - ", conditionMessage(e)); NULL })
for (.k in c("Biomass", "Catch")) {
  validation_plots[[paste0("12_ecosim_ts_vs_old_", tolower(.k))]] <- tryCatch({
    if (is.null(ecosim_ts_cmp)) stop("no comparison")
    d <- ecosim_ts_cmp$m[kind == .k]
    if (!nrow(d)) stop("no ", .k, " series in common")
    s <- ecosim_ts_cmp$summ[kind == .k]
    d <- merge(d, s[, .(fg_new, r)], by = "fg_new")
    d[, panel := paste0(FG_label, " (r = ", sprintf("%.2f", r), ")")]
    d[, panel := factor(panel, levels = unique(panel[order(r)]))]
    dl <- melt(d, id.vars = c("panel", "Year"), measure.vars = c("I_new", "I_old"), variable.name = "series", value.name = "I")
    dl[, series := fifelse(series == "I_new", "New pipeline", "Old model (1995)")]
    ggplot(dl, aes(Year, I, colour = series)) + geom_line() + geom_point(size = 0.6) +
      facet_wrap(~ panel, scales = "free_y", labeller = ggplot2::label_wrap_gen(width = 28)) +
      scale_colour_manual(values = c("New pipeline" = "firebrick", "Old model (1995)" = "grey30")) +
      labs(title = paste0("Ecosim ", tolower(.k), " time series: new vs old model"),
           subtitle = "Each series divided by its mean over the common years; panels sorted by correlation r (lowest first)",
           x = NULL, y = "Relative value", colour = NULL) +
      wm_theme(base_size = 7) + theme(legend.position = "bottom", strip.text = element_text(size = 5.5))
  }, error = function(e) { message("[06_diagnostics.R plot] Ecosim ", .k, " vs old skipped - ", conditionMessage(e)); NULL })
}

## =================================================================
## Extra checks (2026-10-21): F > 1, Ecosim time-series assessment,
## unsurveyed FGs vs other models. Each writes a REVIEW csv, adds a row to
## validation_summary_ALL.csv and, where useful, a page to the PDF.
## =================================================================
.add_summary_row <- function(chk, file, n) {
  validation_summary <<- rbindlist(list(validation_summary[check != chk],
    data.table(check = chk, file = file, status = if (is.na(n)) "not found" else if (n == 0) "found, 0 rows (clean)" else paste0("found, ", n, " row(s) flagged"), n_rows = n)), fill = TRUE)
}

## (a) Fishing mortality above 1 (per year): F_f = (mean catch / A_model) / B_f,
## Ecopath years (02_fisheries.R F_by_fg.csv). F > 1 means the catch is larger
## than the biomass in a year - usually B too low or catch too high/assigned
## to the wrong FG. Review, not an error.
f_hi <- tryCatch({
  fp <- file.path(out_dir, "fisheries", "F_by_fg.csv"); if (!file.exists(fp)) stop("F_by_fg.csv not found")
  x <- fread(fp)[is.finite(F) & F > 1][order(-F)]
  fwrite(x, file.path(csv_out_dir, "F_above_1_REVIEW.csv")); x
}, error = function(e) { message("[06_diagnostics.R] F > 1 check skipped - ", conditionMessage(e)); NULL })
.add_summary_row("Fishing mortality above 1 (F_above_1_REVIEW.csv)", file.path(csv_out_dir, "F_above_1_REVIEW.csv"), if (is.null(f_hi)) NA_integer_ else nrow(f_hi))
if (!is.null(f_hi) && nrow(f_hi)) message("[06_diagnostics.R] F > 1 for ", nrow(f_hi), " FG(s): ", paste(sprintf("%s (%.2f)", f_hi$FG_name, f_hi$F), collapse = ", "))

## (a2) Where does a high F come from? F by country (the catch data are by
## country; MEDITS biomass is by GSA, grouped to the country of each GSA).
## For each FG with F >= REGIONAL_F_MIN (0.5) in the Ecopath years:
##   catch share  c_k = C_k / sum(C)       C_k = mean catch of country k, Ecopath years
##   biomass share b_k = B_k / sum(B)      B_k = sum over its GSAs of D_g x A_g
##     D_g = MEDITS mean density of the FG in GSA g (t/km2, Ecopath years),
##     A_g = model area of GSA g (model_area_by_gsa.csv). GSAs without MEDITS
##     (3 Morocco, 4 Algeria, 12 Tunisia) get the area-weighted mean D of the
##     surveyed GSAs (ASSUMPTION, as in 01's imputation).
##   F_k = F x c_k / b_k                   (the F of the whole model is F = sum C / sum B)
## F_k much above F: that country's catch is high for the biomass the survey
## sees there (catch too high, assigned to this FG, or biomass too low
## there). "survey sees none" = catch in a country whose GSAs have zero
## MEDITS density for the FG. Biomass from stock assessments or literature
## has no survey split; such FGs only show the catch shares.
if (!exists("REGIONAL_F_MIN")) REGIONAL_F_MIN <- 0.5
GSA_COUNTRY <- c(`1` = "Spain", `2` = "Spain", `3` = "Morocco", `4` = "Algeria", `5` = "Spain", `6` = "Spain",
                 `7` = "France", `8` = "France", `9` = "Italy", `10` = "Italy", `11` = "Italy", `12` = "Tunisia")
validation_plots[["12b_F_by_country"]] <- tryCatch({
  fp <- file.path(out_dir, "fisheries", "F_by_fg.csv")
  cp <- file.path(out_dir, "fisheries", "catches_by_country_fleet_sector_year.csv")
  sp <- file.path(out_dir, "biomass", "survey_fg_annual_index.csv")
  ap <- file.path(out_dir, "biomass", "model_area_by_gsa.csv")
  for (f in c(fp, cp, sp, ap)) if (!file.exists(f)) stop(basename(f), " not found")
  yrs <- if (exists("YEAR_ECOPATH")) YEAR_ECOPATH else 1994:1996
  fdt <- fread(fp)[is.finite(F) & F >= REGIONAL_F_MIN, .(FG_num, FG_name, F)]
  if (!nrow(fdt)) stop("no FG with F >= ", REGIONAL_F_MIN)
  cat_k <- fread(cp, select = c("Country", "FG_num", "Year", "Catch_t"))[Year %in% yrs & FG_num %in% fdt$FG_num,
             .(C_t = sum(Catch_t, na.rm = TRUE) / length(yrs)), by = .(FG_num, Country)]
  area <- fread(ap)[, .(GSA = as.integer(GSA), A = area_km2)]
  area[, Country := GSA_COUNTRY[as.character(GSA)]]
  dens <- fread(sp)[Year %in% yrs & FG_num %in% fdt$FG_num, .(D = mean(mean_density, na.rm = TRUE)), by = .(FG_num, GSA)]
  surveyed <- unique(fread(sp, select = "GSA")$GSA)
  bio <- rbindlist(lapply(fdt$FG_num, function(fg) {
    g <- copy(area)[, FG_num := fg]
    g <- merge(g, dens[FG_num == fg, .(GSA, D)], by = "GSA", all.x = TRUE)
    g[GSA %in% surveyed & is.na(D), D := 0]                                  # surveyed, FG never caught there
    d_imp <- if (any(g$GSA %in% surveyed)) g[GSA %in% surveyed, sum(D * A) / sum(A)] else NA_real_
    g[!GSA %in% surveyed, `:=`(D = d_imp, imputed = TRUE)]
    g[is.na(imputed), imputed := FALSE]
    g[, .(B_t = sum(D * A), imputed = all(imputed)), by = .(FG_num, Country)]
  }))
  has_survey <- dens[, .(n = .N), by = FG_num][n > 0, FG_num]
  r <- merge(bio, cat_k, by = c("FG_num", "Country"), all = TRUE)
  r[is.na(C_t), C_t := 0]
  r[!FG_num %in% has_survey, `:=`(B_t = NA_real_, imputed = NA)]
  r[, `:=`(catch_share = C_t / sum(C_t), B_share = B_t / sum(B_t, na.rm = TRUE)), by = FG_num]
  r <- merge(r, fdt, by = "FG_num")
  ## where the model's B comes from (Ecopath_B Reference): the MEDITS split
  ## is exact for MEDITS-based B, only indicative for B from stock
  ## assessments or acoustic surveys
  bref <- tryCatch(as.data.table(openxlsx::read.xlsx(ECOPATH_WORKBOOK_PATH, "Ecopath_B"))[, .(FG_num, ref = as.character(Reference))],
                   error = function(e) data.table(FG_num = integer(), ref = character()))
  bref[, B_source := fifelse(grepl("^MEDITS", ref), "MEDITS", fifelse(grepl("acoustic|MEDIAS", ref, ignore.case = TRUE), "acoustic",
                      fifelse(grepl("stock assessment|ICCAT|SSB", ref, ignore.case = TRUE), "stock assessment", "other")))]
  r <- merge(r, bref[, .(FG_num, B_source)], by = "FG_num", all.x = TRUE)
  r[, F_country := F * catch_share / B_share]
  r[, note := fifelse(is.na(B_share), "no survey biomass for this FG (catch share only)",
              fifelse(C_t > 0 & B_share == 0, "survey sees none here",
              fifelse(imputed %in% TRUE, "no MEDITS in this country: biomass imputed", "")))]
  r[!B_source %in% c("MEDITS", NA), note := trimws(paste0(note, fifelse(nzchar(note), "; ", ""), "model B from ", B_source,
                                                         ": MEDITS split only indicative"))]
  setorder(r, -F, FG_num, -catch_share)
  fwrite(r[, .(FG_num, FG_name, B_source, Country, F_model = F, catch_t = C_t, catch_share, B_share, F_country, note)],
         file.path(csv_out_dir, "F_by_country_REVIEW.csv"))
  top <- r[is.finite(F_country) & catch_share >= 0.05][order(-F_country)][1:min(.N, 8)]
  message("[06_diagnostics.R] F by country (F_by_country_REVIEW.csv): highest - ",
          paste(sprintf("%s in %s %.2g (model F %.2g; %.0f%% of catch, %.0f%% of biomass)", top$FG_name, top$Country, top$F_country, top$F,
                        100 * top$catch_share, 100 * top$B_share), collapse = "; "))
  d <- copy(r)
  d[, fg_txt := sprintf("%d %s (F %.2g%s)", FG_num, FG_name, F, fifelse(B_source %in% c("MEDITS", NA), "", paste0("; B ", B_source)))]
  d[, fg_lab := factor(fg_txt, levels = rev(unique(fg_txt)))]
  d[, lab := fifelse(C_t <= 0, "", fifelse(is.na(B_share), sprintf("c %.0f%%", 100 * catch_share),
             fifelse(B_share == 0, "B = 0", sprintf("%.2g", F_country))))]
  d[, Ffill := pmin(pmax(F_country, 0.01), 100)]
  d[C_t <= 0 | !is.finite(F_country), Ffill := NA]
  d[, Country := factor(Country, levels = c("Spain", "France", "Italy", "Tunisia", "Algeria", "Morocco"))]
  ggplot(d, aes(x = Country, y = fg_lab, fill = Ffill)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = lab, fontface = ifelse(is.finite(F_country) & F_country > 1, "bold", "plain")), size = 2.6) +
    scale_fill_gradient2(low = "#2166ac", mid = "#f7f7f7", high = "#b2182b", midpoint = 0, trans = "log10", na.value = "grey92",
                         limits = c(0.01, 100), oob = scales::squish, name = "F in the country") +
    labs(title = "Where the high fishing mortality comes from: F by country",
         subtitle = paste0("FGs with model F >= ", REGIONAL_F_MIN, " (", paste(range(yrs), collapse = "-"),
                           "). F_country = F x (country's share of the catch) / (its share of the MEDITS biomass).\n",
                           "Red = catch high for the biomass the survey sees there. 'B = 0': catch where the survey finds none.\n",
                           "'c %': no survey split (catch share only); grey: no catch. Morocco, Algeria, Tunisia have no MEDITS:\n",
                           "their biomass share is imputed from the surveyed GSAs. Table: validation/F_by_country_REVIEW.csv"),
         x = NULL, y = NULL) +
    wm_theme(base_size = 9) + theme(panel.grid = element_blank(), legend.position = "right")
}, error = function(e) { message("[06_diagnostics.R plot] F by country skipped - ", conditionMessage(e)); NULL })

## (a3) F by fleet and year: which fleet (country x fleet type) takes the
## fishing mortality of each FG, every year of the catch series.
##   F_{k,f,y} = (C_{k,f,y} / A_model) / B_{f,y}
##   C_{k,f,y} = catch (landings + discards, t) of fleet k on FG f in year y
##               (catches_by_country_fleet_sector_year.csv, 02)
##   B_{f,y}   = FG biomass in year y, with q (t/km2; fg_biomass_q_by_year.csv,
##               01); years without a B value take the FG's Ecopath B
##   A_model   = sum of model_area_by_gsa.csv (km2)
## The fleets add up: the sum over k of F_{k,f,y} is the F of FG f in year y.
## Written for every FG (F_by_fleet_fg_year.csv); drawn for the
## F_FLEET_PLOT_N FGs with the highest mean F, one row per FG and one column
## per country, stacked by fleet type.
if (!exists("F_FLEET_PLOT_N")) F_FLEET_PLOT_N <- 12
validation_plots[["12c_F_by_fleet"]] <- tryCatch({
  cp <- file.path(out_dir, "fisheries", "catches_by_country_fleet_sector_year.csv")
  bp <- file.path(out_dir, "biomass", "fg_biomass_q_by_year.csv")
  ap <- file.path(out_dir, "biomass", "model_area_by_gsa.csv")
  fp <- file.path(out_dir, "fisheries", "F_by_fg.csv")
  for (f in c(cp, bp, ap, fp)) if (!file.exists(f)) stop(basename(f), " not found")
  .num <- function(v) if (is.numeric(v)) v else suppressWarnings(as.numeric(sub(",", ".", v, fixed = TRUE)))   # ";" files with decimal comma
  A_model <- sum(.num(fread(ap)$area_km2), na.rm = TRUE)
  fgn <- fread(fp)[, .(FG_num, FG_name, B_ecopath = .num(Biomass_density_avg))]
  cat_f <- fread(cp, select = c("Country", "FleetType", "FG_num", "Year", "Catch_t"))[, Catch_t := .num(Catch_t)][is.finite(Catch_t) & Catch_t > 0,
             .(C_t = sum(Catch_t)), by = .(Country, FleetType, FG_num, Year)]
  b_y <- fread(bp, select = c("FG_num", "Year", "B_with_q"))[, B_with_q := .num(B_with_q)][is.finite(B_with_q) & B_with_q > 0,
             .(B = mean(B_with_q)), by = .(FG_num, Year)]
  x <- merge(cat_f, b_y, by = c("FG_num", "Year"), all.x = TRUE)
  x <- merge(x, fgn, by = "FG_num", all.x = TRUE)
  x[, B_from := fifelse(is.finite(B), "year", "Ecopath B")][!is.finite(B), B := B_ecopath]
  x <- x[is.finite(B) & B > 0]
  if (!nrow(x)) stop("no catch with a biomass")
  x[, `:=`(Fleet = paste(Country, FleetType, sep = " - "), F = (C_t / A_model) / B)]
  fwrite(x[order(FG_num, Year, -F), .(FG_num, FG_name, Year, Country, FleetType, Fleet, Catch_t = C_t, B_t_km2 = B, B_from, A_model_km2 = A_model, F)],
         file.path(csv_out_dir, "F_by_fleet_fg_year.csv"))
  tot <- x[, .(F = sum(F)), by = .(FG_num, FG_name, Year)][, .(F_mean = mean(F)), by = .(FG_num, FG_name)][order(-F_mean)]
  top <- head(tot[F_mean > 0], F_FLEET_PLOT_N)
  lev <- paste0(top$FG_num, " ", top$FG_name)
  d <- x[FG_num %in% top$FG_num, .(F = sum(F)), by = .(FG = paste0(FG_num, " ", FG_name), Year, Country, FleetType)]
  ## every fleet type in every year (zeros), so the stacked areas close;
  ## fleet types a country never uses on that FG are left out
  d <- d[CJ(FG = unique(d$FG), Year = sort(unique(d$Year)), Country = unique(d$Country), FleetType = unique(d$FleetType)),
         on = .(FG, Year, Country, FleetType)][is.na(F), F := 0]
  d <- d[, if (sum(F) > 0) .SD, by = .(FG, Country, FleetType)]
  d[, FG := factor(FG, levels = lev)]
  ggplot(d, aes(Year, F, fill = FleetType)) + geom_area(position = "stack", colour = NA) +
    facet_grid(FG ~ Country, scales = "free_y", labeller = labeller(FG = label_wrap_gen(22))) +
    labs(title = "Fishing mortality by fleet (country x fleet type) and year",
         subtitle = paste0("F = (fleet catch / model area) / FG biomass of the year; the fleets add up to the F of the FG. ",
                           "The ", nrow(top), " FGs with the highest mean F; all FGs in F_by_fleet_fg_year.csv"),
         x = NULL, y = "F (per year)", fill = "Fleet type") +
    wm_theme(base_size = 8) +
    theme(legend.position = "bottom", strip.text.y = element_text(angle = 0, hjust = 0, size = 6.5),
          strip.text.x = element_text(size = 8, face = "bold"), axis.text.x = element_text(angle = 45, hjust = 1, size = 6),
          panel.spacing = unit(0.25, "lines")) +
    guides(fill = guide_legend(nrow = 3))
}, error = function(e) { message("[06_diagnostics.R plot] F by fleet skipped - ", conditionMessage(e)); NULL })

## (a4) Catch vs biomass behind F, same FGs as 12c: catch per km2
## (sum of fleets / A_model) and FG biomass per km2 per year, log scale.
## F = catch / biomass, so the vertical gap between the lines is F (lines
## crossing: F = 1). A spike in F shows here as a jump in catch or a dip in
## biomass. Points: years whose biomass is the Ecopath B (no B that year).
validation_plots[["12d_F_catch_vs_biomass"]] <- tryCatch({
  ff <- file.path(csv_out_dir, "F_by_fleet_fg_year.csv"); if (!file.exists(ff)) stop("F_by_fleet_fg_year.csv not written")
  x <- fread(ff)
  y <- x[, .(Catch = sum(Catch_t) / A_model_km2[1], Biomass = B_t_km2[1], B_from = B_from[1], F = sum(F)), by = .(FG_num, FG_name, Year)]
  top <- y[, .(F_mean = mean(F)), by = .(FG_num, FG_name)][order(-F_mean)][F_mean > 0][seq_len(min(.N, F_FLEET_PLOT_N))]
  y <- y[FG_num %in% top$FG_num]
  y[, FG := factor(paste0(FG_num, " ", FG_name), levels = paste0(top$FG_num, " ", top$FG_name))]
  dl <- melt(y, id.vars = c("FG", "Year", "B_from"), measure.vars = c("Catch", "Biomass"), variable.name = "what", value.name = "t_km2")
  ggplot(dl[t_km2 > 0], aes(Year, t_km2, colour = what)) + geom_line(linewidth = 0.6) +
    geom_point(data = dl[t_km2 > 0 & what == "Biomass" & B_from == "Ecopath B"], size = 0.8, shape = 1) +
    scale_y_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver()) + facet_wrap(~ FG, scales = "free_y", ncol = 3, labeller = labeller(FG = label_wrap_gen(30))) +
    scale_colour_manual(values = c(Catch = "#d73027", Biomass = "#1f77b4")) +
    labs(title = "Catch and biomass behind F, by year",
         subtitle = paste0("t/km2, log scale; the gap between the lines is F (catch above biomass: F > 1). ",
                           "Open points: no biomass that year, Ecopath B used"),
         x = NULL, y = "t/km2 (log scale)", colour = NULL) +
    wm_theme(base_size = 8) + theme(legend.position = "bottom")
}, error = function(e) { message("[06_diagnostics.R plot] Catch vs biomass skipped - ", conditionMessage(e)); NULL })

## (a5) Our F compared with the F of the single-stock assessments, by
## species and year: how far the model's fishing mortality is from what the
## stock assessments report.
##   Ours:  F_s,y = C_s,y / B_s,y
##          C_s,y = landings + discards of species s in year y, whole model
##                  area (t; catch_species_by_fg_year.csv, 02; FAO names
##                  matched to scientific names with the ASFIS list)
##          B_s,y = sum over the FGs of s of B_f,y x p_s,f x A_model
##                  B_f,y = FG biomass with q (t/km2; fg_biomass_q_by_year.csv)
##                  p_s,f = share of s in the FG biomass (prop_with_q,
##                          fg_species_biomass_q.csv; constant over years)
##                  A_model = sum of model_area_by_gsa.csv (km2)
##   Stock assessments (gfcm_saf_stock_assessments_ALL.csv, 01b; RAM Legacy
##   F for the stocks filled from RAM Legacy):
##          Fbar   = the assessment's F over its age range (instantaneous,
##                   F_label says which ages), combined over the stocks of
##                   the species used in the model, weighted by biomass
##          SA C/B = the assessment's own catch / biomass (summed over the
##                   same stocks): a harvest rate like ours, so the most
##                   like-for-like comparison. Where the assessment gives
##                   SSB only, C/SSB is higher than C / total biomass.
## Differences to expect even when both are right: Fbar is for the fully
## selected ages only (higher than C/B); the stocks do not cover the whole
## model area (SA_area_share); ours spreads the FG catch over the FG
## biomass seen by the survey.
## Written to F_vs_stock_assessment.csv (species x year) and
## F_vs_stock_assessment_by_stock.csv (stock x year).
F_VS_SA <- NULL
validation_plots[["12e_F_vs_stock_assessment"]] <- tryCatch({
  sap <- file.path(pcloud_dir, "data/fisheries/GFCM_SAF/gfcm_saf_stock_assessments_ALL.csv")
  cp <- file.path(out_dir, "fisheries", "catch_species_by_fg_year.csv")
  bp <- file.path(out_dir, "biomass", "fg_biomass_q_by_year.csv")
  pp <- file.path(out_dir, "biomass", "fg_species_biomass_q.csv")
  ap <- file.path(out_dir, "biomass", "model_area_by_gsa.csv")
  for (f in c(sap, cp, bp, pp, ap)) if (!file.exists(f)) stop(basename(f), " not found")
  asf <- head(list.files(file.path(pcloud_dir, "data"), pattern = "^ASFIS_sp.*\\.csv$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE), 1)
  if (!length(asf)) stop("ASFIS species list (ASFIS_sp_*.csv) not found under data/ - needed to match catch names to species")
  .num <- function(v) if (is.numeric(v)) v else suppressWarnings(as.numeric(sub(",", ".", v, fixed = TRUE)))
  .gsas <- function(g) { v <- suppressWarnings(as.numeric(trimws(unlist(strsplit(as.character(g), "[,;_-]"))))); floor(v[is.finite(v)]) }
  ## F for tables written before F was read (PDFs already downloaded, offline)
  .lib <- file.path(git_dir, "WMed-EwEbuilder", "lib_gfcm_saf_online.R")
  if (!exists("gfcm_saf_add_F", mode = "function") && file.exists(.lib)) source(.lib, local = TRUE)
  if (exists("gfcm_saf_add_F", mode = "function")) tryCatch(gfcm_saf_add_F(sap), error = function(e) message("[F vs SA] F not added to the SAF table: ", conditionMessage(e)))

  ## --- ours
  ma <- fread(ap)[, .(GSA = as.integer(GSA), area_km2 = .num(area_km2))]
  A_model <- sum(ma$area_km2, na.rm = TRUE)
  nm <- unique(fread(asf, encoding = "UTF-8", select = c("English_name", "Scientific_Name"))[nzchar(English_name)], by = "English_name")
  ct <- fread(cp, encoding = "UTF-8")
  ct[, C := rowSums(cbind(.num(Landings_t), .num(Discards_t)), na.rm = TRUE)]
  ## one catch source per species and year: GFCM and STECF FDI both have rows
  ## from 2014 and adding them counted the catch twice; GFCM where it has the
  ## species that year (same series as the years before 2014), FDI otherwise
  if ("source" %in% names(ct)) ct <- ct[, if (any(source == "GFCM")) .SD[source == "GFCM"] else .SD, by = .(Species, Year)]
  ct <- merge(ct, nm, by.x = "Species", by.y = "English_name")
  ct <- ct[, .(C_t = sum(C)), by = .(species = Scientific_Name, FG_num, Year)]
  pr <- fread(pp, encoding = "UTF-8", select = c("FG_num", "FG_name", "Species", "prop_with_q"))[, .(FG_num, FG_name, species = Species, p = .num(prop_with_q))]
  by <- fread(bp, select = c("FG_num", "Year", "B_with_q"))[, .(B = mean(.num(B_with_q), na.rm = TRUE)), by = .(FG_num, Year)]

  ## --- stock assessments
  sa <- fread(sap, encoding = "UTF-8")
  for (v in c("F", "F_label")) if (!v %in% names(sa)) sa[, (v) := NA]
  sa <- sa[use_for_biomass %in% TRUE]
  sa[, `:=`(F = .num(F), catches = .num(catches), biomass = .num(biomass), year = as.integer(year))]
  ## RAM Legacy F for the stocks taken from RAM Legacy
  rd <- list.files(file.path(pcloud_dir, "data/fisheries/STAR_RAMLegacy/ram_legacy_cache"), "^DBdata\\.RData$", recursive = TRUE, full.names = TRUE)
  if (length(rd) && any(grepl("RAM", sa$source))) tryCatch({
    e <- new.env(); load(rd[1], envir = e)
    tv <- as.data.table(e$timeseries_values_views)[is.finite(F), .(stock_key = stockid, year = as.integer(year), F_ram = F)]
    sa[tv, on = c("stock_key", "year"), `:=`(F = fifelse(is.finite(F), F, i.F_ram))]
    sa[grepl("RAM", source) & is.finite(F) & (is.na(F_label) | F_label == ""), F_label := "RAM Legacy F"]
  }, error = function(e) message("[F vs SA] RAM Legacy F not read: ", conditionMessage(e)))
  sa <- sa[species %in% ct$species & (is.finite(F) | (is.finite(catches) & is.finite(biomass) & biomass > 0))]
  if (!nrow(sa)) stop("no assessed stock with F or catch/biomass for a species in the catch")
  sa[, HR := fifelse(is.finite(catches) & is.finite(biomass) & biomass > 0, catches / biomass, NA_real_)]
  sa[, area_share := vapply(gsa, function(g) sum(ma[GSA %in% .gsas(g), area_km2]) / A_model, 1)]

  ## our F for the assessed species
  sp_fg <- merge(pr[species %in% sa$species & is.finite(p) & p > 0], by, by = "FG_num", allow.cartesian = TRUE)
  b_sp <- sp_fg[, .(B_t = sum(B * p) * A_model, FGs = paste(unique(paste0(FG_num, " ", FG_name)), collapse = ", ")), by = .(species, Year)]
  ours <- merge(ct[species %in% sa$species, .(C_t = sum(C_t)), by = .(species, Year)], b_sp, by = c("species", "Year"))
  ours[, F_ours := C_t / B_t]
  ours <- ours[is.finite(F_ours)]
  if (!nrow(ours)) stop("no catch with a biomass for the assessed species")

  ## per stock
  st <- merge(sa[, .(species, stock_key, gsa, Year = year, F_SA = F, F_label, SA_catch_t = catches, SA_biomass_t = biomass,
                     biomass_type, SA_C_over_B = HR, SA_area_share = area_share, source)],
              ours[, .(species, Year, F_ours)], by = c("species", "Year"), all.x = TRUE)
  st[, `:=`(ratio_vs_Fbar = F_ours / F_SA, ratio_vs_SA_C_over_B = F_ours / SA_C_over_B)]
  fwrite(st[order(species, stock_key, Year)], file.path(csv_out_dir, "F_vs_stock_assessment_by_stock.csv"))
  ## per species: stocks combined (Fbar weighted by biomass; C/B as sums)
  agg <- sa[, .(SA_Fbar = if (any(is.finite(F))) weighted.mean(F[is.finite(F)], fifelse(is.finite(biomass[is.finite(F)]), biomass[is.finite(F)], 1)) else NA_real_,
                SA_C_over_B = if (any(is.finite(HR))) sum(catches[is.finite(HR)]) / sum(biomass[is.finite(HR)]) else NA_real_,
                n_stocks = uniqueN(stock_key), stocks = paste(sort(unique(stock_key)), collapse = ", "),
                SA_area_share = sum(unique(data.table(stock_key, area_share))$area_share),
                biomass_type = paste(sort(unique(na.omit(biomass_type[nzchar(biomass_type)]))), collapse = "/")), by = .(species, Year = year)]
  res <- merge(ours, agg, by = c("species", "Year"), all = TRUE)
  res[, `:=`(ratio_vs_Fbar = F_ours / SA_Fbar, ratio_vs_SA_C_over_B = F_ours / SA_C_over_B)]
  res <- res[species %in% res[is.finite(ratio_vs_Fbar) | is.finite(ratio_vs_SA_C_over_B), unique(species)]]
  fwrite(res[order(species, Year), .(species, FGs, Year, catch_t = C_t, biomass_t = B_t, F_ours, SA_Fbar, SA_C_over_B, biomass_type,
                                     n_stocks, stocks, SA_area_share, ratio_vs_Fbar, ratio_vs_SA_C_over_B)],
         file.path(csv_out_dir, "F_vs_stock_assessment.csv"))
  sm <- res[, .(years = sum(is.finite(ratio_vs_Fbar) | is.finite(ratio_vs_SA_C_over_B)),
                median_ratio_vs_Fbar = median(ratio_vs_Fbar[is.finite(ratio_vs_Fbar)]),
                median_ratio_vs_SA_C_over_B = median(ratio_vs_SA_C_over_B[is.finite(ratio_vs_SA_C_over_B)])), by = species]
  message("[06_diagnostics.R] F vs stock assessments (median of our F / assessment, over the years both exist):\n  ",
          paste(sprintf("%s: x%.2g vs Fbar, x%.2g vs assessment C/B (%d yr)", sm$species, sm$median_ratio_vs_Fbar,
                        sm$median_ratio_vs_SA_C_over_B, sm$years), collapse = "\n  "),
          "\n  -> F_vs_stock_assessment.csv, F_vs_stock_assessment_by_stock.csv")
  F_VS_SA <- list(res = res, st = st, sm = sm)

  ## plot: one panel per species
  res[, lab := paste0(species, "\n", n_stocks[which.max(n_stocks)], " stock(s), ",
                      round(100 * max(SA_area_share, na.rm = TRUE)), "% of model area"), by = species]
  lv <- res[, .(m = max(F_ours, SA_Fbar, na.rm = TRUE)), by = .(species, lab)][order(species)]$lab
  res[, lab := factor(lab, levels = lv)]
  dl <- melt(res, id.vars = c("lab", "Year"), measure.vars = c("F_ours", "SA_Fbar", "SA_C_over_B"), variable.name = "what", value.name = "F")[is.finite(F) & F > 0]
  dl[, what := factor(what, levels = c("F_ours", "SA_Fbar", "SA_C_over_B"),
                      labels = c("This model: catch / biomass", "Stock assessment: Fbar", "Stock assessment: catch / biomass"))]
  st[, lab := res$lab[match(species, res$species)]]
  y0 <- min(res[is.finite(F_ours), Year]) - 5               # the years of our catch series (RAM Legacy goes back to the 1940s)
  dl <- dl[Year >= y0]; st <- st[Year >= y0]
  ggplot(dl, aes(Year, F, colour = what, linetype = what)) +
    geom_line(data = st[is.finite(F_SA) & F_SA > 0 & !is.na(lab)], aes(Year, F_SA, group = stock_key), inherit.aes = FALSE,
              colour = "grey70", linewidth = 0.4) +
    geom_line(linewidth = 1) + geom_point(size = 1.2) +
    scale_y_log10(labels = function(x) format(x, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)) +
    scale_x_continuous(breaks = function(l) seq(ceiling(l[1] / 10) * 10, floor(l[2] / 10) * 10, by = 10), expand = expansion(mult = 0.02)) +
    scale_colour_manual(values = c("#c0392b", "black", "#2471a3")) +
    scale_linetype_manual(values = c("solid", "solid", "22")) +
    facet_wrap(~ lab, ncol = 3, scales = "free_y") +
    labs(title = "Fishing mortality: this model vs single-stock assessments",
         subtitle = paste0("Grey: Fbar of each assessed stock. Black and blue: the stocks used in the model combined ",
                           "(Fbar weighted by biomass).\nLog scale. Table: validation/F_vs_stock_assessment.csv"),
         x = NULL, y = "F (per year)", colour = NULL, linetype = NULL) +
    wm_theme(base_size = 13) +
    theme(legend.position = "bottom", strip.text = element_text(size = 11, face = "italic"),
          strip.background = element_rect(fill = "grey95"), panel.grid.minor = element_blank(),
          plot.background = element_rect(fill = "white", colour = NA))
}, error = function(e) { message("[06_diagnostics.R plot] F vs stock assessment skipped - ", conditionMessage(e)); NULL })

## (a6) Same comparison as one number per species and year: our F divided
## by the assessment value (1 = same; 0.5-2 shaded). Points: years.
validation_plots[["12f_F_ratio_vs_stock_assessment"]] <- tryCatch({
  if (!exists("F_VS_SA") || is.null(F_VS_SA)) stop("F vs stock assessment not computed")
  r <- melt(F_VS_SA$res, id.vars = c("species", "Year"), measure.vars = c("ratio_vs_Fbar", "ratio_vs_SA_C_over_B"),
            variable.name = "vs", value.name = "ratio")[is.finite(ratio) & ratio > 0]
  r[, vs := factor(vs, levels = c("ratio_vs_SA_C_over_B", "ratio_vs_Fbar"),
                   labels = c("vs assessment catch / biomass", "vs assessment Fbar"))]
  o <- r[, .(m = median(ratio)), by = species][order(m)]$species
  r[, species := factor(species, levels = o)]
  md <- r[, .(ratio = median(ratio)), by = .(species, vs)]
  ggplot(r, aes(ratio, species, colour = vs)) +
    annotate("rect", xmin = 0.5, xmax = 2, ymin = -Inf, ymax = Inf, fill = "grey90") +
    geom_vline(xintercept = 1, linewidth = 0.6) +
    geom_point(position = position_dodge(width = 0.6), alpha = 0.45, size = 1.8) +
    geom_point(data = md, position = position_dodge(width = 0.6), shape = 23, size = 4, fill = "white", stroke = 1.2) +
    scale_x_log10(labels = function(x) format(x, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)) +
    scale_colour_manual(values = c("#2471a3", "black")) +
    labs(title = "How far is our F from the stock assessments?",
         subtitle = "Our F / assessment value, one point per year; diamond = median.\n1 = same; shaded: within a factor of 2. Log scale",
         x = "Our F / stock assessment", y = NULL, colour = NULL) +
    wm_theme(base_size = 13) +
    theme(legend.position = "bottom", axis.text.y = element_text(face = "italic"), panel.grid.minor = element_blank(),
          plot.background = element_rect(fill = "white", colour = NA))
}, error = function(e) { message("[06_diagnostics.R plot] F ratio vs stock assessment skipped - ", conditionMessage(e)); NULL })
.add_summary_row("F vs single-stock assessments: species with median our F / assessment C/B outside 0.5-2 (F_vs_stock_assessment.csv)",
                 file.path(csv_out_dir, "F_vs_stock_assessment.csv"),
                 if (!exists("F_VS_SA") || is.null(F_VS_SA)) NA_integer_ else
                   F_VS_SA$sm[is.finite(median_ratio_vs_SA_C_over_B) & (median_ratio_vs_SA_C_over_B < 0.5 | median_ratio_vs_SA_C_over_B > 2), .N])

## (a7) F of each assessed stock inside the stock's own GSAs: our catch and
## biomass in those GSAs next to the assessment's catch, biomass and F, so a
## difference can be traced to the catch or to the biomass. Every assessed
## stock is shown, also those not used in the model (use_for_biomass FALSE:
## an overlapping joint stock is used instead).
##   C_k,y = sum over the GFCM country x division catch of the species, each
##           cell times its share inside the stock's GSAs; share = species
##           biomass in the cell's GSAs that are in the stock / biomass in all
##           the cell's GSAs (catch_species_country_division_year.csv, 02;
##           species_biomass_by_gsa.csv, 01)
##   B_k,y = species biomass / q in the stock's GSAs, surveyed strata
##           (species_biomass_by_gsa_year.csv, 01); B_raw = B x q (no q)
##   F_ours = C / B ; F_ours_raw = C / B_raw
##   Ratios ours / assessment: catch should be ~1; biomass ~1 against a total
##   biomass and ~1-3 against an SSB (SSB is ~30-70% of the total biomass)
F_BY_STOCK <- NULL
validation_plots[["12g_F_by_stock_own_gsas"]] <- tryCatch({
  sap <- file.path(pcloud_dir, "data/fisheries/GFCM_SAF/gfcm_saf_stock_assessments_ALL.csv")
  cdp <- file.path(out_dir, "fisheries", "catch_species_country_division_year.csv")
  byp <- file.path(out_dir, "biomass", "species_biomass_by_gsa_year.csv")
  bmp <- file.path(out_dir, "biomass", "species_biomass_by_gsa.csv")
  qp  <- file.path(out_dir, "biomass", "catchability_q_by_species.csv")
  for (f in c(sap, cdp, byp, bmp)) if (!file.exists(f)) stop(basename(f), " not found (run 01 and 02 with this version first)")
  asf <- head(list.files(file.path(pcloud_dir, "data"), pattern = "^ASFIS_sp.*\\.csv$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE), 1)
  if (!length(asf)) stop("ASFIS species list (ASFIS_sp_*.csv) not found under data/")
  .num <- function(v) if (is.numeric(v)) v else suppressWarnings(as.numeric(sub(",", ".", v, fixed = TRUE)))
  .gs <- function(g) { v <- suppressWarnings(as.numeric(trimws(unlist(strsplit(as.character(g), "[,;_-]"))))); unique(floor(v[is.finite(v)])) }
  nm <- unique(fread(asf, encoding = "UTF-8", select = c("English_name", "Scientific_Name"))[nzchar(English_name)], by = "English_name")
  cd <- merge(fread(cdp, encoding = "UTF-8", colClasses = list(character = "GSAs")), nm, by.x = "Species", by.y = "English_name")
  cd <- cd[, .(C = sum(.num(Catch_t), na.rm = TRUE)), by = .(species = Scientific_Name, Year, GSAs)]
  byr <- fread(byp, encoding = "UTF-8")[, .(B = sum(.num(biomass_t), na.rm = TRUE)), by = .(species = ScientificName, GSA = as.integer(AreaID), Year)]
  bm <- fread(bmp, encoding = "UTF-8")[, .(Bm = sum(.num(biomass_t), na.rm = TRUE)), by = .(species = ScientificName, GSA = as.integer(AreaID))]
  qq <- if (file.exists(qp)) fread(qp, encoding = "UTF-8")[, .(q = mean(.num(q_resolved), na.rm = TRUE)), by = .(species = ScientificName)] else
    data.table(species = character(), q = numeric())
  sa <- fread(sap, encoding = "UTF-8")
  for (v in c("F", "F_label", "use_for_biomass")) if (!v %in% names(sa)) sa[, (v) := NA]
  sa <- sa[species %in% cd$species & species %in% byr$species]
  if (!nrow(sa)) stop("no assessed species with catch and biomass by GSA")
  sa[, `:=`(F = .num(F), catches = .num(catches), biomass = .num(biomass), year = as.integer(year))]
  out <- rbindlist(lapply(split(sa, by = c("species", "stock_key")), function(s) {
    sp <- s$species[1]; G <- .gs(s$gsa[1])
    cells <- unique(cd[species == sp, .(GSAs)])
    cells[, share := vapply(GSAs, function(x) {
      cg <- .gs(x)
      if (!length(cg)) return(0)
      if (all(cg %in% G)) return(1)
      b <- bm[species == sp & GSA %in% cg]
      if (!nrow(b) || sum(b$Bm) <= 0) return(length(intersect(cg, G)) / length(cg))
      sum(b[GSA %in% G, Bm]) / sum(b$Bm)
    }, 1)]
    c_k <- merge(cd[species == sp], cells, by = "GSAs")[, .(C_ours = sum(C * share)), by = Year]
    b_k <- byr[species == sp & GSA %in% G, .(B_ours = sum(B), GSAs_with_B = paste(sort(unique(GSA)), collapse = ",")), by = Year]
    m <- s[, .(Year = year, F_SA = F, F_label, C_SA = catches, B_SA = biomass, biomass_type, use_for_biomass)]
    m <- merge(merge(m, c_k, by = "Year", all.x = TRUE), b_k, by = "Year", all.x = TRUE)
    m[, `:=`(species = sp, stock_key = s$stock_key[1], gsa = paste(G, collapse = ","))]
    m
  }), fill = TRUE)
  out <- merge(out, qq, by = "species", all.x = TRUE)
  out[, B_ours_raw := B_ours * fifelse(is.finite(q), q, 1)]
  out[, `:=`(F_ours = C_ours / B_ours, F_ours_raw = C_ours / B_ours_raw, SA_C_over_B = C_SA / B_SA,
             catch_ratio = C_ours / C_SA, biomass_ratio = B_ours / B_SA, biomass_ratio_raw = B_ours_raw / B_SA)]
  for (v in names(out)) if (is.numeric(out[[v]])) set(out, which(!is.finite(out[[v]])), v, NA)
  setcolorder(out, intersect(c("species", "stock_key", "gsa", "use_for_biomass", "Year", "C_ours", "C_SA", "catch_ratio", "B_ours", "B_ours_raw", "q",
                               "B_SA", "biomass_type", "biomass_ratio", "biomass_ratio_raw", "F_ours", "F_ours_raw", "SA_C_over_B", "F_SA", "F_label",
                               "GSAs_with_B"), names(out)))
  fwrite(out[order(species, stock_key, Year)], file.path(csv_out_dir, "F_by_stock_own_gsas.csv"))
  ## Catchability implied by the assessments, read by 01_biomass.R on the next
  ## run (CATCHABILITY_FROM_ASSESSMENTS): the method the literature table uses
  ## for hake, red mullet, rose shrimp and Norway lobster (q from GSA 6
  ## assessments, Lloret-Lloret 2023), applied to every assessed species.
  ##   q_k,y   = B_raw_k,y / B_total_k,y  (survey biomass without q / assessment total biomass, same GSAs and year)
  ##   B_total = assessment biomass, or SSB / s_SSB where the assessment gives SSB
  ##   s_SSB   = SSB share of the total biomass: SSB_SHARE_OF_TOTAL (hake 0.42, the builder's SSB/TB), else 0.5 (ASSUMPTION)
  ##   species q = median over the years of the stocks used for biomass (non-overlapping), bounded to 0.005-1
  ## B_raw does not depend on q, so the table does not feed back on itself.
  if (!exists("SSB_SHARE_OF_TOTAL")) SSB_SHARE_OF_TOTAL <- c("Merluccius merluccius" = 0.42)
  qa <- out[use_for_biomass %in% TRUE & is.finite(B_ours_raw) & B_ours_raw > 0 & is.finite(B_SA) & B_SA > 0]
  if (nrow(qa)) {
    qa[, s_ssb := fifelse(grepl("SSB", biomass_type, ignore.case = TRUE),
                          fifelse(species %in% names(SSB_SHARE_OF_TOTAL), unname(SSB_SHARE_OF_TOTAL[species]), 0.5), 1)]
    qa[, q_y := B_ours_raw / (B_SA / s_ssb)]
    qa <- qa[, .(q_assessment = min(1, max(0.005, median(q_y))), q_literature = q[1], n_years = .N,
                 stocks = paste(unique(stock_key), collapse = ", "), biomass_type = paste(unique(biomass_type), collapse = ", "),
                 ssb_share = paste(unique(s_ssb), collapse = ", "), years = paste(range(Year), collapse = "-")), by = species]
    qa[, ssb_share_source := fifelse(species %in% names(SSB_SHARE_OF_TOTAL), "SSB_SHARE_OF_TOTAL", fifelse(grepl("SSB", biomass_type), "0.5 ASSUMPTION", "total biomass"))]
    ## used only where it is well supported; otherwise the literature q stays
    qa[, `:=`(use = n_years >= 5 & q_assessment >= 0.02,
              reason = fcase(n_years < 5, "literature q kept: fewer than 5 years with survey and assessment biomass",
                             q_assessment < 0.02, "literature q kept: survey hardly samples it (q < 0.02; the assessment covers areas or depths outside the survey)",
                             q_assessment >= 1, "used, at the upper bound: survey biomass without q already above the assessment total",
                             default = "used"))]
    fwrite(qa[order(species)], file.path(csv_out_dir, "catchability_q_from_assessments.csv"))
    message("[06_diagnostics.R] Catchability implied by the assessments (q literature -> q assessment): ",
            paste(sprintf("%s %.3g -> %.3g%s", qa$species, qa$q_literature, qa$q_assessment, ifelse(qa$use, "", " (not used)")), collapse = "; "),
            "\n  -> catchability_q_from_assessments.csv (used by 01_biomass.R on the next run; CATCHABILITY_FROM_ASSESSMENTS = FALSE to keep the literature q)")
  }
  ## one row per stock: medians over the years, and where the difference comes from
  .med <- function(x) if (any(is.finite(x))) median(x[is.finite(x)]) else NA_real_
  sm <- out[, .(years = sum(is.finite(catch_ratio) & is.finite(biomass_ratio)),
                catch_ratio = .med(catch_ratio), biomass_ratio = .med(biomass_ratio), biomass_ratio_raw = .med(biomass_ratio_raw),
                F_ours = .med(F_ours), F_ours_raw = .med(F_ours_raw), SA_C_over_B = .med(SA_C_over_B), F_SA = .med(F_SA),
                q = q[1], biomass_type = biomass_type[1]), by = .(species, stock_key, gsa, use_for_biomass)]
  sm[, `:=`(lo = fifelse(grepl("SSB", biomass_type, ignore.case = TRUE), 1, 0.5), hi = fifelse(grepl("SSB", biomass_type, ignore.case = TRUE), 3, 2))]
  sm[, `:=`(c_bad = is.finite(catch_ratio) & (catch_ratio < 0.5 | catch_ratio > 2), b_bad = is.finite(biomass_ratio) & (biomass_ratio < lo | biomass_ratio > hi))]
  sm[, issue := fcase(!is.finite(catch_ratio) | !is.finite(biomass_ratio), "not enough data",
                      c_bad & b_bad, "catch and biomass",
                      c_bad, fifelse(catch_ratio > 2, "catch higher", "catch lower"),
                      b_bad, fifelse(biomass_ratio > hi, "biomass higher", "biomass lower"),
                      default = "consistent")]
  sm[, q_explains := b_bad & is.finite(biomass_ratio_raw) & biomass_ratio_raw >= lo & biomass_ratio_raw <= hi]
  sm[, c("c_bad", "b_bad") := NULL]
  fwrite(sm[order(species, stock_key)], file.path(csv_out_dir, "F_by_stock_own_gsas_summary.csv"))
  message("[06_diagnostics.R] F by stock in its own GSAs (median over years; ours / assessment):\n  ",
          paste(sprintf("%s %s: catch x%.2g, biomass x%.2g (x%.2g without q), F ours %.2g vs assessment C/B %.2g -> %s",
                        sm$species, sm$stock_key, sm$catch_ratio, sm$biomass_ratio, sm$biomass_ratio_raw, sm$F_ours, sm$SA_C_over_B, sm$issue),
                collapse = "\n  "),
          "\n  -> F_by_stock_own_gsas.csv, F_by_stock_own_gsas_summary.csv")
  F_BY_STOCK <- sm
  d <- melt(sm[years > 0], id.vars = c("species", "stock_key", "use_for_biomass"),
            measure.vars = c("catch_ratio", "biomass_ratio", "biomass_ratio_raw"), variable.name = "what", value.name = "ratio")[is.finite(ratio) & ratio > 0]
  if (!nrow(d)) stop("no stock with catch and biomass in the same years")
  d[, what := factor(what, levels = c("catch_ratio", "biomass_ratio", "biomass_ratio_raw"),
                     labels = c("Catch", "Biomass, survey / q", "Biomass, survey without q"))]
  d[, lab := paste0(species, "  ", stock_key, ifelse(use_for_biomass %in% TRUE, "", " (not used)"))]
  d[, lab := factor(lab, levels = rev(unique(d[order(species, stock_key), lab])))]
  ggplot(d, aes(ratio, lab, colour = what, shape = what)) +
    annotate("rect", xmin = 0.5, xmax = 3, ymin = -Inf, ymax = Inf, fill = "grey92") +
    geom_vline(xintercept = 1, linewidth = 0.5) +
    geom_point(size = 2.6, stroke = 1.1) +
    scale_x_log10(labels = function(x) format(x, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)) +
    scale_colour_manual(values = c("#D55E00", "#0072B2", "#56B4E9")) + scale_shape_manual(values = c(17, 16, 1)) +
    labs(title = "Where does the F difference come from? Each assessed stock in its own GSAs",
         subtitle = paste0("Ours / assessment, median over years. Shaded 0.5-3: catch should be ~1, biomass ~1-3 against an SSB.\n",
                           "Table: validation/F_by_stock_own_gsas_summary.csv"),
         x = "Ours / stock assessment (log scale)", y = NULL, colour = NULL, shape = NULL) +
    wm_theme(base_size = 12) +
    theme(legend.position = "bottom", axis.text.y = element_text(face = "italic"), panel.grid.major.y = element_line(colour = "grey92"))
}, error = function(e) { message("[06_diagnostics.R plot] F by stock in its own GSAs skipped - ", conditionMessage(e)); NULL })
.add_summary_row("F by stock in its own GSAs: stocks whose catch or biomass differs from the assessment (F_by_stock_own_gsas_summary.csv)",
                 file.path(csv_out_dir, "F_by_stock_own_gsas_summary.csv"),
                 if (is.null(F_BY_STOCK)) NA_integer_ else F_BY_STOCK[!issue %in% c("consistent", "not enough data"), .N])

## (b) Time series assessment: every Ecosim_ts series (biomass B_, catch L_,
## effort...) described by years with data, first/last year, longest gap,
## coefficient of variation CV = sd/mean, and the largest year-to-year jump
## max(x_t / x_t-1, x_t-1 / x_t). Flags: fewer than 5 years; gap > 5 years;
## CV > 1; jump > 5x (possible spike or source change).
ts_assess <- tryCatch({
  if (!"Ecosim_ts" %in% wb_sheets) stop("new workbook has no Ecosim_ts sheet")
  ts <- .read_ts_sheet(ECOPATH_WORKBOOK_PATH, "Ecosim_ts")[is.finite(value) & value > 0]
  if (!nrow(ts)) stop("Ecosim_ts has no values")
  a <- ts[order(Year), {
    yrs <- Year; gaps <- diff(yrs) - 1
    jump <- if (.N > 1) max(pmax(value[-1] / value[-.N], value[-.N] / value[-1])) else NA_real_
    .(n_years = .N, first = min(yrs), last = max(yrs), longest_gap = if (.N > 1) max(gaps) else NA_real_,
      CV = if (.N > 1) sd(value) / mean(value) else NA_real_, max_jump = jump)
  }, by = .(type, target)]
  a[, flag := trimws(paste(fifelse(n_years < 5, "few years;", ""), fifelse(!is.na(longest_gap) & longest_gap > 5, "long gap;", ""),
                           fifelse(!is.na(CV) & CV > 1, "very variable (CV > 1);", ""), fifelse(!is.na(max_jump) & max_jump > 5, "jump > 5x;", "")))]
  a[flag == "", flag := "ok"]
  fwrite(a[order(flag == "ok", type, target)], file.path(csv_out_dir, "ecosim_ts_assessment_REVIEW.csv"))
  list(a = a, ts = ts)
}, error = function(e) { message("[06_diagnostics.R] Time series assessment skipped - ", conditionMessage(e)); NULL })
.add_summary_row("Ecosim time series assessment (ecosim_ts_assessment_REVIEW.csv)", file.path(csv_out_dir, "ecosim_ts_assessment_REVIEW.csv"),
                 if (is.null(ts_assess)) NA_integer_ else ts_assess$a[flag != "ok", .N])
validation_plots[["13_ecosim_ts_assessment"]] <- tryCatch({
  if (is.null(ts_assess)) stop("no assessment")
  d <- merge(ts_assess$ts, ts_assess$a[, .(type, target, flag)], by = c("type", "target"))
  d[, series := paste(type, target)]
  d[, series := factor(series, levels = rev(sort(unique(series))))]
  ggplot(d, aes(Year, series, fill = flag != "ok")) + geom_tile() +
    scale_fill_manual(values = c(`FALSE` = "grey55", `TRUE` = "firebrick"), labels = c("ok", "flagged")) +
    labs(title = "Ecosim time series: years with data", subtitle = "Red = flagged (few years, gap > 5 years, CV > 1 or jump > 5x) - see ecosim_ts_assessment_REVIEW.csv",
         x = NULL, y = NULL, fill = NULL) + wm_theme(base_size = 9) +
    ## one row per series (often 60+): small y labels on the fixed-size PDF
    ## page; the PNG is drawn taller with larger labels (STEP C below)
    theme(legend.position = "bottom", axis.text.y = element_text(size = 5), plot.title = element_text(size = 12),
          plot.subtitle = element_text(size = 8))
}, error = function(e) { message("[06_diagnostics.R plot] Time series assessment skipped - ", conditionMessage(e)); NULL })

## (c) Unsurveyed FGs vs other models: this model's Ecopath_B (t WW/km2 of
## model area) next to the old 1995 Western Med model and other
## Mediterranean EwE models (validation_reference_tables/
## unsurveyed_fg_other_models.csv - add rows as you find them). Values per
## km2 depend on each model's area (a small coastal model has more seagrass
## per km2), so the model area is shown with every value.
other_cmp <- tryCatch({
  ref_path <- file.path(VALIDATION_REFERENCE_DIR, "unsurveyed_fg_other_models.csv")
  ref <- if (file.exists(ref_path)) fread(ref_path) else data.table()
  ours <- comparison_dt[metric == "Biomass", .(FG_name, ours = new_value, old_1995 = old_value)]
  ## Unsurveyed FG list: the one 01b writes (follows the FG file), else ref table FGs
  ul <- file.path(out_dir, "biomass", "unsurveyed_fg_not_matched_REVIEW.csv")
  unsurv <- unique(c(if (file.exists(ul)) fread(ul)[in_FG_file == TRUE & !grepl("^left for Ecopath", method), FG_name], ref$FG_name))
  ours <- ours[FG_name %in% unsurv]
  long <- rbindlist(list(
    ours[, .(FG_name, model = "This model (GSAs 1-12)", B = ours, area_km2 = if (exists("NEW_MODEL_AREA_KM2")) NEW_MODEL_AREA_KM2 else NA_real_)],
    ours[is.finite(old_1995), .(FG_name, model = "Old WMed 1995 model", B = old_1995, area_km2 = if (exists("OLD_MODEL_AREA_KM2")) OLD_MODEL_AREA_KM2 else 846002)],
    if (nrow(ref)) ref[, .(FG_name, model = model, B = as.numeric(B_t_WW_km2), area_km2 = as.numeric(area_km2))]), fill = TRUE)
  long <- long[is.finite(B) & B > 0]
  long[, ratio_to_ours := B / long[model == "This model (GSAs 1-12)"][match(long$FG_name, FG_name), B]]
  fwrite(long[order(FG_name, model)], file.path(csv_out_dir, "unsurveyed_fg_vs_other_models_REVIEW.csv")); long
}, error = function(e) { message("[06_diagnostics.R] Unsurveyed FGs vs other models skipped - ", conditionMessage(e)); NULL })
.add_summary_row("Unsurveyed FGs vs other models (unsurveyed_fg_vs_other_models_REVIEW.csv)", file.path(csv_out_dir, "unsurveyed_fg_vs_other_models_REVIEW.csv"),
                 if (is.null(other_cmp)) NA_integer_ else other_cmp[model != "This model (GSAs 1-12)" & (ratio_to_ours > 10 | ratio_to_ours < 0.1), .N])
validation_plots[["14_unsurveyed_fg_vs_other_models"]] <- tryCatch({
  if (is.null(other_cmp) || !nrow(other_cmp)) stop("no values")
  d <- copy(other_cmp)[, lab := paste0(model, fifelse(is.finite(area_km2), paste0(" (", format(round(area_km2), big.mark = ","), " km2)"), ""))]
  ggplot(d, aes(B, FG_name, colour = lab)) + geom_point(size = 2) + scale_x_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver()) +
    labs(title = "Unsurveyed FGs: this model vs other Mediterranean EwE models",
         subtitle = "t WW/km2 of each model's own area (log scale) - a small coastal model has more seagrass/coastal FGs per km2; see unsurveyed_fg_vs_other_models_REVIEW.csv",
         x = "Biomass (t WW/km2, log)", y = NULL, colour = NULL) + wm_theme(base_size = 7) + theme(legend.position = "bottom")
}, error = function(e) { message("[06_diagnostics.R plot] Unsurveyed vs other models skipped - ", conditionMessage(e)); NULL })

## (d) PREBAL (Link 2010): before balancing, log biomass, P/B and Q/B
## should fall smoothly with trophic level (TL). Groups far off the
## regression line (|residual| > 2 SD) are worth a second look.
## TL_i = 1 + sum_j DC_ij * TL_j, where DC_ij is the share of prey j in the
## diet of predator i (Ecopath_diet sheet). Primary producers, detritus and
## discards (diet column sum = 0) have TL = 1. Solved by iteration.
prebal <- tryCatch({
  if (!"Ecopath_diet" %in% wb_sheets) stop("no Ecopath_diet sheet")
  dm <- as.data.table(openxlsx::read.xlsx(ECOPATH_WORKBOOK_PATH, sheet = "Ecopath_diet"))
  pred_cols <- grep("^Predator_[0-9]+_", names(dm), value = TRUE)
  pred_num  <- as.integer(sub("^Predator_([0-9]+)_.*$", "\\1", pred_cols))
  prey_num  <- suppressWarnings(as.integer(dm$Prey_FG_num))
  keep      <- is.finite(prey_num)                                 # drops an 'Import' row if present
  DC <- as.matrix(dm[keep, ..pred_cols]); DC[!is.finite(DC)] <- 0
  fg_all <- sort(unique(c(pred_num, prey_num[keep])))
  TL <- setNames(rep(1, length(fg_all)), fg_all)
  for (.it in 1:200) {                                             # converges in < 50 iterations
    TL_old <- TL
    for (k in seq_along(pred_cols)) {
      w <- DC[, k]; s <- sum(w)
      if (s > 0) TL[as.character(pred_num[k])] <- 1 + sum(w / s * TL[as.character(prey_num[keep])])   # diet rescaled to 1
    }
    if (max(abs(TL - TL_old)) < 1e-6) break
  }
  tl_dt <- data.table(FG_num = as.integer(names(TL)), TL = as.numeric(TL))
  bb <- read_sheet_safe("Ecopath_B", c("FG_num", "FG_name", "Biomass"))
  pq <- read_sheet_safe("Ecopath_PBQB", c("FG_num", "PB_FG", "QB_FG"))
  ## A group with an empty diet column gets TL = 1. That is right for
  ## primary producers (Q/B = 0, or a plant/phytoplankton name), detritus
  ## and discards, but not for a consumer whose diet is still missing
  ## (corals and gorgonians, meso- and microzooplankton, suprabenthos
  ## until their literature diets are filled): those would sit at TL 1
  ## and pull the PREBAL fit, so they are left out, with a message.
  .no_diet <- pred_num[colSums(DC) <= 0]
  if (length(.no_diet)) {
    .qb0 <- if (!is.null(pq)) pq[is.finite(as.numeric(QB_FG)) & as.numeric(QB_FG) == 0, FG_num] else integer(0)
    .prod <- bb[grepl("phytoplankton|posidonia|cymodocea|seagrass|macroalgae|algae|detritus|discard", FG_name, ignore.case = TRUE), FG_num]
    .cons <- setdiff(.no_diet, c(.qb0, .prod))
    if (length(.cons)) {
      tl_dt[FG_num %in% .cons, TL := NA_real_]
      message("[06_diagnostics.R] PREBAL: ", length(.cons), " consumer FG(s) with an empty diet left out (their TL would be 1): ",
              paste(bb[FG_num %in% .cons, paste(FG_num, FG_name)], collapse = ", "))
    }
  }
  tl_dt <- tl_dt[!is.na(TL)]
  d <- merge(tl_dt, bb[, .(FG_num, FG_name, B = as.numeric(Biomass))], by = "FG_num")
  if (!is.null(pq)) d <- merge(d, pq[, .(FG_num, PB = as.numeric(PB_FG), QB = as.numeric(QB_FG))], by = "FG_num", all.x = TRUE)
  d <- d[!grepl("detritus|discard", FG_name, ignore.case = TRUE)]
  long <- melt(d, id.vars = c("FG_num", "FG_name", "TL"), measure.vars = intersect(c("B", "PB", "QB"), names(d)),
               variable.name = "metric", value.name = "value")[is.finite(value) & value > 0]
  long[, log10_value := log10(value)]
  long[, c("fit", "resid") := {
    m <- lm(log10_value ~ TL); list(fitted(m), resid(m))
  }, by = metric]
  long[, flag := abs(resid) > 2 * sd(resid), by = metric]
  slopes <- long[, .(slope_log10_per_TL = coef(lm(log10_value ~ TL))[2]), by = metric]
  slopes[, pct_change_per_TL := round(100 * (10^slope_log10_per_TL - 1), 1)]
  fwrite(long[order(metric, -flag, FG_num)], file.path(csv_out_dir, "prebal_REVIEW.csv"))
  fwrite(slopes, file.path(csv_out_dir, "prebal_slopes.csv"))
  message("[06_diagnostics.R] PREBAL slopes (% change per TL): ",
          paste(slopes$metric, slopes$pct_change_per_TL, sep = " ", collapse = "; "),
          ". Flagged groups (|residual| > 2 SD): ", long[flag == TRUE, .N], ".")
  list(long = long, slopes = slopes)
}, error = function(e) { message("[06_diagnostics.R] PREBAL skipped - ", conditionMessage(e)); NULL })
.add_summary_row("PREBAL: log B, P/B, Q/B vs trophic level (prebal_REVIEW.csv)", file.path(csv_out_dir, "prebal_REVIEW.csv"),
                 if (is.null(prebal)) NA_integer_ else prebal$long[flag == TRUE, .N])
validation_plots[["15_prebal"]] <- tryCatch({
  if (is.null(prebal)) stop("no PREBAL data")
  labs_map <- c(B = "Biomass (t/km2)", PB = "P/B (1/year)", QB = "Q/B (1/year)")
  d  <- copy(prebal$long)[, panel := factor(labs_map[as.character(metric)], levels = labs_map)]
  sl <- copy(prebal$slopes)[, panel := factor(labs_map[as.character(metric)], levels = labs_map)]
  sl[, txt := paste0(ifelse(pct_change_per_TL > 0, "+", ""), pct_change_per_TL, "% per TL")]
  p <- ggplot(d, aes(TL, value)) +
    geom_smooth(method = "lm", formula = y ~ x, colour = "grey40", fill = "grey85") +
    geom_point(aes(colour = flag), size = 1.6) +
    (if (requireNamespace("ggrepel", quietly = TRUE)) ggrepel::geom_text_repel(data = d[flag == TRUE], aes(label = FG_name), size = 2.2, colour = "firebrick", min.segment.length = 0)
     else geom_text(data = d[flag == TRUE], aes(label = FG_name), size = 2.2, vjust = -0.7, colour = "firebrick", check_overlap = TRUE)) +
    geom_text(data = sl, aes(x = -Inf, y = Inf, label = txt), hjust = -0.1, vjust = 1.5, size = 2.6, inherit.aes = FALSE) +
    scale_y_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver()) + facet_wrap(~ panel, scales = "free_y", ncol = 3) +
    scale_colour_manual(values = c(`FALSE` = "grey30", `TRUE` = "firebrick"), labels = c("within 2 SD", "> 2 SD from line")) +
    labs(title = "PREBAL: biomass, P/B and Q/B against trophic level (before balancing)",
         subtitle = "Log scale. Line = linear fit of log10(value) on TL. Expect a steady decline with TL; red groups are > 2 SD from the line (prebal_REVIEW.csv)",
         x = "Trophic level (from Ecopath_diet)", y = NULL, colour = NULL) +
    wm_theme(base_size = 8) + theme(legend.position = "bottom")
  p
}, error = function(e) { message("[06_diagnostics.R plot] PREBAL skipped - ", conditionMessage(e)); NULL })

## (e) Data pedigree (data-quality index per FG and input), using the EwE
## pedigree categories (Christensen & Walters 2004; EwE User Guide). Each
## input source in the workbook is mapped to a category and its index
## (0 = no data / estimated by Ecopath, 1 = local, high-precision data).
## The mapping is a regex table: edit PEDIGREE_RULES (or supply
## PEDIGREE_RULES_FILE with columns input, pattern, index, category) to
## change it. First matching row wins; Biomass rules match the start of the
## Ecopath_B Reference text (which names the source first).
if (!exists("PEDIGREE_RULES", envir = .GlobalEnv, inherits = FALSE)) PEDIGREE_RULES <- rbindlist(list(
  ## Biomass (Ecopath_B Reference)
  ## Departures from the EwE table (project decision 2026-10-23): EwE gives
  ## 0 to "estimated by Ecopath" and to "from other model". Here B estimated
  ## from a fixed EE gets 0.2 (it still rests on a set EE and on the
  ## predators' consumption), and the ISIMIP hindcast (forced by observed
  ## climate) 0.4 (approximate/indirect).
  data.table(input = "B", pattern = "^__NA_B__$",                 index = 0.2, category = "Estimated by Ecopath from a fixed EE (indirect)"),
  ## custom region (01): values borrowed from the Western Med run
  data.table(input = "B", pattern = "^habitat map:",               index = 0.4, category = "Approximate (Western Med habitat biomass x mapped share in the region)"),
  data.table(input = "B", pattern = "^no .* mapped inside the region", index = 0.4, category = "Approximate (habitat not mapped in the region, B = 0)"),
  data.table(input = "B", pattern = "^Western Med density",        index = 0.2, category = "From another area (Western Med density per km2)"),
  data.table(input = "B", pattern = "^marine megafauna",           index = 0.4, category = "Approximate or indirect method (field density x body mass)"),
  data.table(input = "B", pattern = "^benthic habitat",            index = 0.4, category = "Approximate or indirect method (habitat cover x site density)"),
  data.table(input = "B", pattern = "^primary producer|ISIMIP",    index = 0.4, category = "Approximate (ISIMIP ocean-model hindcast, observed climate)"),
  data.table(input = "B", pattern = "^(ICCAT )?stock assessment",  index = 0.7, category = "Sampling-based, low precision (stock assessment)"),
  data.table(input = "B", pattern = "^Per-GSA acoustic|^MEDIAS",   index = 1.0, category = "Sampling-based, high precision (acoustic survey of the model area)"),
  data.table(input = "B", pattern = "^MEDITS",                     index = 1.0, category = "Sampling-based, high precision (trawl survey of the model area)"),
  data.table(input = "B", pattern = "^$",                          index = 0.0, category = "Guesstimate (placeholder biomass, no data)"),
  ## P/B and Q/B (PB_source / QB_source, with the FG Reference)
  data.table(input = "PBQB", pattern = "EcoBase",                         index = 0.2, category = "From other model (EcoBase)"),
  data.table(input = "PBQB", pattern = "parameter studies",               index = 0.8, category = "Same species, similar system (published estimates)"),
  data.table(input = "PBQB", pattern = "empirical",                       index = 0.5, category = "Empirical relationship"),
  ## Diet (diet_provenance_by_predator_fg.csv: diet_source + diet_ref)
  data.table(input = "Diet", pattern = "MAISHA.*\\(([5-9]|[1-9][0-9]+) study", index = 1.0, category = "Quantitative, detailed (>= 5 Mediterranean studies)"),
  data.table(input = "Diet", pattern = "MAISHA",                          index = 0.7, category = "Quantitative but limited (1-4 Mediterranean studies)"),
  data.table(input = "Diet", pattern = "DIETITEMS",                       index = 0.5, category = "Quantitative, other systems (FishBase DIETITEMS)"),
  data.table(input = "Diet", pattern = "FOODITEMS",                       index = 0.2, category = "Qualitative, prey presence only (FishBase FOODITEMS)"),
  data.table(input = "Diet", pattern = "still_missing|^$",                index = 0.0, category = "General knowledge / no data"),
  ## Catch (Ecopath_L landings)
  data.table(input = "L", pattern = "^landed$",                           index = 0.7, category = "National statistics (FDI / GFCM landings)"),
  data.table(input = "L", pattern = "^none$",                             index = NA_real_, category = "No landings recorded"),
  ## Discards: landings x discard ratio (FishMIP, Mediterranean-wide, by FG;
  ## STECF FDI reported discards from 2014) - an indirect estimate
  data.table(input = "Di", pattern = "^discarded$",                       index = 0.4, category = "Approximate (landings x discard ratio)"),
  data.table(input = "Di", pattern = "^none$",                            index = NA_real_, category = "No discards recorded")
))
if (exists("PEDIGREE_RULES_FILE", envir = .GlobalEnv, inherits = FALSE) && file.exists(PEDIGREE_RULES_FILE))
  PEDIGREE_RULES <- fread(file = PEDIGREE_RULES_FILE)

.pedigree_of <- function(inp, txt) {
  rules <- PEDIGREE_RULES[input == inp]
  out <- data.table(index = rep(NA_real_, length(txt)), category = NA_character_)
  txt[is.na(txt)] <- ""
  for (r in seq_len(nrow(rules))) {
    hit <- is.na(out$category) & grepl(rules$pattern[r], txt, ignore.case = TRUE)
    out[hit, `:=`(index = rules$index[r], category = rules$category[r])]
  }
  out[is.na(category), category := "Not classified - add a rule"]
  out
}

pedigree <- tryCatch({
  bb <- read_sheet_safe("Ecopath_B", c("FG_num", "FG_name", "Biomass", "Reference"))
  ped_B <- bb[, .(FG_num, FG_name, input = "B",
                  source = fifelse(!is.finite(as.numeric(Biomass)), "__NA_B__", as.character(Reference)))]
  pq <- read_sheet_safe("Ecopath_PBQB", c("FG_num", "PB_source", "QB_source"))
  ped_PQ <- if (is.null(pq)) NULL else rbindlist(list(
    pq[, .(FG_num, input = "P/B", source = paste(PB_source, if ("Reference" %in% names(pq)) Reference else ""))],
    pq[, .(FG_num, input = "Q/B", source = paste(QB_source, if ("Reference" %in% names(pq)) Reference else ""))]))
  dp_path <- file.path(out_dir, "diet", "diet_provenance_by_predator_fg.csv")
  ped_D <- if (file.exists(dp_path)) {
    dp <- fread(file = dp_path)
    merge(dp[, .(FG_name, input = "Diet", source = paste(diet_source, diet_ref))], bb[, .(FG_num, FG_name)], by = "FG_name")
  } else NULL
  .fleet_total <- function(sheet, inp, word) {
    if (!sheet %in% wb_sheets) return(NULL)
    x <- as.data.table(openxlsx::read.xlsx(ECOPATH_WORKBOOK_PATH, sheet = sheet))
    fcols <- setdiff(names(x), c("FG_num", "FG_name"))
    tot <- rowSums(as.matrix(x[, lapply(.SD, function(v) suppressWarnings(as.numeric(v))), .SDcols = fcols]), na.rm = TRUE)
    data.table(FG_num = as.integer(x$FG_num), input = inp, source = fifelse(tot > 0, word, "none"))
  }
  ped_L  <- .fleet_total("Ecopath_L",  "L",  "landed")
  ped_Di <- .fleet_total("Ecopath_Di", "Di", "discarded")
  allp <- rbindlist(list(ped_B[, .(FG_num, input, source)], ped_PQ, ped_D[, .(FG_num, input, source)], ped_L, ped_Di), fill = TRUE)
  allp[, rule_input := fcase(input == "B", "B", input %in% c("P/B", "Q/B"), "PBQB", input == "Diet", "Diet", input == "L", "L", input == "Di", "Di")]
  allp[, c("index", "category") := .pedigree_of(rule_input[1], source), by = rule_input]
  allp <- merge(allp, bb[, .(FG_num, FG_name)], by = "FG_num", all.x = TRUE)
  ## Diet of the FGs taken from dietcalcR: its own pedigree (biomass-weighted
  ## score of the selected studies of the FG's species), not the regex rule
  .dcp <- file.path(out_dir, "diet", "dietcalc", "dietcalc_diet_pedigree.csv")
  if (file.exists(.dcp) && !is.null(ped_D)) {
    .dp <- fread(file = .dcp)
    .dcfg <- dp[diet_source == "dietcalc", FG_name]
    .dp <- .dp[FG_name %in% .dcfg & is.finite(as.numeric(diet_pedigree))]
    if (nrow(.dp)) {
      allp[input == "Diet" & FG_name %in% .dp$FG_name, `:=`(index = round(as.numeric(.dp$diet_pedigree[match(FG_name, .dp$FG_name)]), 2),
                                                           category = "dietcalcR diet pedigree (scores of the selected studies)")]
      message("[06_diagnostics.R] Diet pedigree of ", nrow(.dp), " FG(s) from dietcalcR.")
    }
  }
  allp <- allp[!grepl("detritus|discard", FG_name, ignore.case = TRUE)]
  allp[, source := substr(sub("^__NA_B__$", "Biomass left for Ecopath (EE fixed)", source), 1, 200)]
  setcolorder(allp, c("FG_num", "FG_name", "input", "index", "category", "source"))
  allp[, rule_input := NULL]
  fwrite(allp[order(FG_num, input)], file.path(csv_out_dir, "pedigree_REVIEW.csv"))
  ## Pedigree sheet in ecopath_ecosim_inputs.xlsx: one row per FG, one
  ## column per input (index 0-1, EwE pedigree categories), in the order of
  ## the EwE pedigree table; categories and sources in pedigree_REVIEW.csv.
  tryCatch({
    .w <- dcast(allp[, .(FG_num, input = factor(input, levels = c("B", "L", "Di", "P/B", "Q/B", "Diet")), index)],
                FG_num ~ input, value.var = "index", drop = FALSE)
    setnames(.w, c("P/B", "Q/B"), c("PB", "QB"), skip_absent = TRUE)
    .w <- merge(bb[, .(FG_num, FG_name)], .w, by = "FG_num", all.x = TRUE)
    .w[, Mean_index := round(rowMeans(as.matrix(.SD), na.rm = TRUE), 2), .SDcols = intersect(c("B", "L", "Di", "PB", "QB", "Diet"), names(.w))]
    .w[!is.finite(Mean_index), Mean_index := NA_real_]
    setcolorder(.w, intersect(c("FG_num", "FG_name", "B", "L", "Di", "PB", "QB", "Diet", "Mean_index"), names(.w)))
    .wb <- openxlsx::loadWorkbook(ECOPATH_WORKBOOK_PATH)
    if ("Pedigree" %in% names(.wb)) openxlsx::removeWorksheet(.wb, "Pedigree")
    openxlsx::addWorksheet(.wb, "Pedigree")
    openxlsx::writeData(.wb, "Pedigree", .w[order(FG_num)])
    openxlsx::saveWorkbook(.wb, ECOPATH_WORKBOOK_PATH, overwrite = TRUE)
    message("[06_diagnostics.R] Pedigree sheet written to ", basename(ECOPATH_WORKBOOK_PATH), " (columns B, L, Di, PB, QB, Diet; index 0-1).")
  }, error = function(e) message("[06_diagnostics.R] Pedigree sheet not written - ", conditionMessage(e)))
  ## Overall pedigree index P = (1/n) * sum_i sum_j I_ij / J_i  (mean over FGs of the mean index over inputs)
  fg_mean <- allp[is.finite(index), .(mean_index = mean(index)), by = .(FG_num, FG_name)]
  message("[06_diagnostics.R] Pedigree: overall index = ", round(mean(fg_mean$mean_index), 2),
          " (0 = no local data, 1 = all local high-precision); unclassified sources: ",
          allp[category == "Not classified - add a rule", .N], " (see pedigree_REVIEW.csv).")
  allp
}, error = function(e) { message("[06_diagnostics.R] Pedigree skipped - ", conditionMessage(e)); NULL })
.add_summary_row("Data pedigree per FG and input (pedigree_REVIEW.csv)", file.path(csv_out_dir, "pedigree_REVIEW.csv"),
                 if (is.null(pedigree)) NA_integer_ else pedigree[category == "Not classified - add a rule" | (is.finite(index) & index < 0.3), .N])
## (f) Custom region: FGs whose biomass was borrowed from the Western Med run
.cust_p <- file.path(out_dir, "biomass", "custom_fg_biomass_from_westmed_REVIEW.csv")
if (file.exists(.cust_p)) {
  .cust <- tryCatch(fread(file = .cust_p), error = function(e) NULL)
  .add_summary_row("Custom region: biomass borrowed from the Western Med run (custom_fg_biomass_from_westmed_REVIEW.csv)", .cust_p,
                   if (is.null(.cust)) NA_integer_ else .cust[grepl("^REVIEW", review), .N])
  if (!is.null(.cust) && any(grepl("^REVIEW", .cust$review)))
    message("[06_diagnostics.R] Custom region smaller than a GSA: ", .cust[grepl("^REVIEW", review), .N],
            " FG(s) use the Western Med density per km2 and may be biased - review custom_fg_biomass_from_westmed_REVIEW.csv.")
}
validation_plots[["16_pedigree"]] <- tryCatch({
  if (is.null(pedigree)) stop("no pedigree")
  d <- copy(pedigree)
  d[, FG_lab := factor(paste(FG_num, FG_name), levels = rev(unique(paste(FG_num, FG_name)[order(FG_num)])))]
  d[, input := factor(input, levels = c("B", "L", "Di", "P/B", "Q/B", "Diet"))]
  p <- ggplot(d, aes(input, FG_lab, fill = index)) + geom_tile(colour = "white") +
    geom_text(aes(label = ifelse(is.finite(index), sprintf("%.1f", index), "")), size = 1.8) +
    scale_fill_gradient(low = "#f4c7a1", high = "#2b7a78", limits = c(0, 1), na.value = "grey90") +
    labs(title = "Data pedigree by FG and input (EwE pedigree index)",
         subtitle = "0 = estimated by Ecopath / no data; 0.2 = other model; 0.4-0.5 = indirect or empirical; 0.7 = sampling or national statistics; 1 = local detailed data. Grey = no landings or discards.",
         x = NULL, y = NULL, fill = "Index") + wm_theme(base_size = 6)
  p
}, error = function(e) { message("[06_diagnostics.R plot] Pedigree skipped - ", conditionMessage(e)); NULL })

fwrite(validation_summary, file.path(csv_out_dir, "validation_summary_ALL.csv"))

## 18) Discard rate by vessel group vs GFCM SoMFi 2025 (Figure/Table 22:
## average discard rate of vessel groups, western Mediterranean, 2015-2025).
## This model's rate per group = sum D / sum (L + D) over the fleet table
## (02, catches_by_country_fleet_sector_year.csv), years of the reference
## period that the model covers, all countries and per country. Our fleet
## types per vessel group: validation_reference_tables/
## gfcm_somfi2025_discard_rates_by_vessel_group.csv (model_fleet_types).
validation_plots[["18_discard_rate_vs_somfi"]] <- tryCatch({
  ref <- read_validation_reference("gfcm_somfi2025_discard_rates_by_vessel_group.csv",
                                   c("vessel_group", "discard_rate_pct", "period", "model_fleet_types"))
  fp <- file.path(out_dir, "fisheries", "catches_by_country_fleet_sector_year.csv")
  if (!file.exists(fp)) stop("catches_by_country_fleet_sector_year.csv not found - run 02 first")
  fl <- fread(fp)
  yrs <- as.integer(unlist(strsplit(ref$period[1], "-"))); yrs <- seq(yrs[1], yrs[length(yrs)])
  fl <- fl[Year %in% yrs & is.finite(Landings_t)]
  map <- ref[, .(FleetType = trimws(unlist(strsplit(model_fleet_types, ";")))), by = vessel_group]
  fl <- merge(fl, map, by = "FleetType")
  if (!nrow(fl)) stop("no fleet rows for the SoMFi vessel groups in ", ref$period[1])
  tot <- fl[, .(landings_t = sum(Landings_t, na.rm = TRUE), discards_t = sum(Discard_t, na.rm = TRUE)), by = vessel_group][, Country := "All countries"]
  cty <- fl[, .(landings_t = sum(Landings_t, na.rm = TRUE), discards_t = sum(Discard_t, na.rm = TRUE)), by = .(vessel_group, Country)]
  cmp <- rbindlist(list(tot, cty), use.names = TRUE)
  cmp[, model_rate_pct := 100 * discards_t / (landings_t + discards_t)]
  cmp <- merge(cmp, ref[, .(vessel_group, somfi_rate_pct = discard_rate_pct)], by = "vessel_group")
  cmp[, ratio := fifelse(somfi_rate_pct > 0, model_rate_pct / somfi_rate_pct, NA_real_)]
  cmp[, flag := Country == "All countries" & !is.na(ratio) & (ratio > 2 | ratio < 0.5)]
  fwrite(cmp[order(vessel_group, Country != "All countries", Country)], file.path(csv_out_dir, "discard_rate_vs_somfi2025_REVIEW.csv"))
  .add_summary_row("Discard rate by vessel group vs GFCM SoMFi 2025 (all countries outside 0.5-2x)",
                   file.path(csv_out_dir, "discard_rate_vs_somfi2025_REVIEW.csv"), cmp[flag == TRUE, .N])
  message("[06_diagnostics.R] Discard rate vs SoMFi 2025 (", min(fl$Year), "-", max(fl$Year), "): ",
          paste(cmp[Country == "All countries", sprintf("%s %.1f%% (SoMFi %g%%)", vessel_group, model_rate_pct, somfi_rate_pct)], collapse = "; "), ".")
  cmp[, vessel_group := factor(vessel_group, levels = ref$vessel_group)]
  cmp[, Country := factor(Country, levels = c("All countries", sort(setdiff(unique(Country), "All countries"))))]
  ggplot(cmp, aes(x = Country, y = model_rate_pct, fill = Country == "All countries")) +
    geom_col(width = 0.7) +
    geom_hline(aes(yintercept = somfi_rate_pct), colour = "firebrick", linewidth = 0.8) +
    geom_text(data = unique(cmp[, .(vessel_group, somfi_rate_pct)]), aes(x = Inf, y = somfi_rate_pct, label = paste0("SoMFi ", somfi_rate_pct, "%")),
              inherit.aes = FALSE, hjust = 1.05, vjust = -0.5, colour = "firebrick", size = 2.8) +
    geom_text(aes(label = sprintf("%.1f", model_rate_pct)), vjust = -0.3, size = 2.4) +
    facet_wrap(~ vessel_group, scales = "free_y") +
    scale_fill_manual(values = c(`TRUE` = "#0b4f6c", `FALSE` = "#8fb8c9"), guide = "none") +
    labs(title = "Discard rate by vessel group: this model vs GFCM SoMFi 2025 (western Mediterranean)",
         subtitle = paste0("Share of the catch discarded, ", min(fl$Year), "-", max(fl$Year), ", from the fleet table (02). Red line: SoMFi 2025 average 2015-2025 (Figure 22)"),
         x = NULL, y = "Discards (% of catch)") +
    wm_theme(base_size = 8) + theme(axis.text.x = element_text(angle = 35, hjust = 1))
}, error = function(e) { message("[06_diagnostics.R plot] discard rate vs SoMFi skipped - ", conditionMessage(e)); NULL })

## 17) Other Ecopath models of the area (reference models): B, P/B, Q/B
## Every CSV in pcloud_dir/data/validation_reference_models/ is one model
## (file name = model name), e.g. the EwE "Basic input" table exported as
## CSV. Columns (names matched loosely, decimal commas read): group name
## ("Group name"/FG_name), biomass ("Biomass in habitat area (t/km^2)"/
## Biomass), "Hab area (proportion)" (B x it = B per km2 of the model
## area), P/B, Q/B and P/Q ("Production / consumption": P/B = P/Q x Q/B
## where P/B is blank, as Ecopath does). Groups are matched to this
## model's FGs by <model>_crosswalk.csv next to it (columns ref_group,
## WMed_FG_num; blank = no counterpart), else a WMed_FG_num column, else
## the names. Several of its groups on one FG: B summed, P/B and Q/B
## biomass-weighted means. Both models' B are densities (t/km2) of their
## own areas, so they compare directly; a ratio this/reference outside
## 0.5-2 is flagged, as in the comparison with the 1995 model.
.ref_dir <- file.path(pcloud_dir, "data", "validation_reference_models")
.ref_files <- if (dir.exists(.ref_dir)) list.files(.ref_dir, "\\.csv$", full.names = TRUE, ignore.case = TRUE) else character(0)
.ref_files <- .ref_files[!grepl("_crosswalk\\.csv$", .ref_files, ignore.case = TRUE)]   # crosswalks are not models
if (!length(.ref_files)) message("[06_diagnostics.R] Reference models: none (put CSVs in ", .ref_dir, " to compare B, P/B and Q/B with other models).")
for (.rf in .ref_files) local({
  mdl <- sub("\\.csv$", "", basename(.rf), ignore.case = TRUE)
  res <- tryCatch({
    ## header = TRUE: the EwE export starts with an empty header cell, and
    ## some data.table versions then guess "no header" (columns V1, V2, ...)
    r <- fread(.rf, encoding = "UTF-8", header = TRUE)
    if (all(grepl("^V[0-9]+$", names(r)))) {                       # still no header: take the row that holds the column names
      hr <- which(apply(r, 1, function(z) any(grepl("group|name|biomass", z, ignore.case = TRUE))))[1]
      if (!is.na(hr)) { setnames(r, make.unique(ifelse(is.na(unlist(r[hr])) | unlist(r[hr]) == "", paste0("V", seq_along(r)), unlist(r[hr])))); r <- r[-(1:hr)] }
    }
    col <- function(al) resolve_col(names(r), al)
    c_nm <- col(c("FG_name", "Group", "Group_name", "Name", "FG"))
    c_b <- col(c("Biomass", "B", "Biomass_t_km2", "Biomass in habitat area (t/km^2)", "Biomass (t/km^2)"))
    c_pb <- col(c("PB", "P/B", "PB_yr", "Production_Biomass", "Production / biomass (/year)"))
    c_qb <- col(c("QB", "Q/B", "QB_yr", "Consumption_Biomass", "Consumption / biomass (/year)"))
    c_pq <- col(c("PQ", "P/Q", "Production / consumption")); c_hab <- col(c("Hab area (proportion)", "Habitat area"))
    c_map <- col(c("WMed_FG_num", "FG_num", "Model_FG_num"))
    if (is.na(c_nm) || all(is.na(c(c_b, c_pb, c_qb)))) stop("needs a group-name column and at least one of Biomass, PB, QB (found: ", paste(names(r), collapse = ", "), ")")
    num <- function(cn) if (is.na(cn)) NA_real_ else parse_num_eu(r[[cn]])
    rr <- data.table(ref_group = trimws(as.character(r[[c_nm]])), B_ref = num(c_b), PB_ref = num(c_pb), QB_ref = num(c_qb),
                     PQ_ref = num(c_pq), hab = num(c_hab),
                     FG_num = if (!is.na(c_map)) suppressWarnings(as.integer(r[[c_map]])) else NA_integer_)
    rr[is.finite(hab) & hab > 0 & hab < 1, B_ref := B_ref * hab]               # biomass per km2 of that model's whole area
    rr[!is.finite(PB_ref) & is.finite(PQ_ref) & is.finite(QB_ref), PB_ref := PQ_ref * QB_ref]
    rr <- rr[nzchar(ref_group) & !(is.na(B_ref) & is.na(PB_ref) & is.na(QB_ref))]   # header rows of multi-stanza groups
    cw_f <- file.path(dirname(.rf), paste0(mdl, "_crosswalk.csv"))
    if (file.exists(cw_f)) {
      ## WMed_FG_name (preferred: FG numbers change between FG files) or
      ## WMed_FG_num; a blank cell = no counterpart in this model
      cw <- fread(cw_f, encoding = "UTF-8")
      has_nm <- "WMed_FG_name" %in% names(cw); has_num <- "WMed_FG_num" %in% names(cw)
      if (!"ref_group" %in% names(cw) || !(has_nm || has_num)) stop(basename(cw_f), " needs columns ref_group and WMed_FG_name (or WMed_FG_num)")
      .ix <- match(normalize_name(rr$ref_group), normalize_name(cw$ref_group))
      rr[, cw_name := if (has_nm) trimws(as.character(cw$WMed_FG_name))[.ix] else NA_character_]
      rr[!is.na(cw_name) & !nzchar(cw_name), cw_name := NA_character_]
      rr[, FG_num := if (has_num && !has_nm) suppressWarnings(as.integer(cw$WMed_FG_num))[.ix] else NA_integer_]
      no_counterpart <- rr[!is.na(.ix) & is.na(FG_num) & is.na(cw_name), ref_group]
    } else no_counterpart <- character(0)
    new_b <- read_sheet_safe("Ecopath_B", c("FG_num", "FG_name", "Biomass"))
    new_pq <- read_sheet_safe("Ecopath_PBQB", c("FG_num", "PB_FG", "QB_FG"))
    nw <- new_b[, .(FG_num = as.integer(FG_num), FG_name, B_new = suppressWarnings(as.numeric(Biomass)))]
    if (!is.null(new_pq)) nw <- merge(nw, new_pq[, .(FG_num = as.integer(FG_num), PB_new = suppressWarnings(as.numeric(PB_FG)),
                                                     QB_new = suppressWarnings(as.numeric(QB_FG)))], by = "FG_num", all.x = TRUE)
    if ("cw_name" %in% names(rr)) {                               # crosswalk by name -> this run's FG numbers
      rr[!is.na(cw_name), FG_num := nw$FG_num[match(normalize_name(cw_name), normalize_name(nw$FG_name))]]
      .lost <- rr[!is.na(cw_name) & is.na(FG_num), unique(cw_name)]
      if (length(.lost)) message("[06_diagnostics.R] Reference model ", mdl, ": crosswalk FG name(s) not in this run's FGs: ",
                                 paste(.lost, collapse = ", "), " - fix WMed_FG_name in ", basename(cw_f), ".")
    }
    hit <- is.na(rr$FG_num) & !rr$ref_group %in% no_counterpart   # not in the crosswalk: match the names
    rr[hit, FG_num := nw$FG_num[match(normalize_name(ref_group), normalize_name(nw$FG_name))]]
    unm <- rr[is.na(FG_num) & !ref_group %in% no_counterpart, ref_group]
    w <- function(x, b) if (all(is.na(x))) NA_real_ else if (sum(b[!is.na(x)], na.rm = TRUE) > 0) sum(x * b, na.rm = TRUE) / sum(b[!is.na(x)], na.rm = TRUE) else mean(x, na.rm = TRUE)
    agg <- rr[!is.na(FG_num), .(ref_groups = paste(ref_group, collapse = " + "),
                                B_ref = if (all(is.na(B_ref))) NA_real_ else sum(B_ref, na.rm = TRUE),
                                PB_ref = w(PB_ref, B_ref), QB_ref = w(QB_ref, B_ref)), by = FG_num]
    cmp <- merge(nw, agg, by = "FG_num")
    long <- rbindlist(list(cmp[, .(FG_num, FG_name, ref_groups, metric = "Biomass (t/km2)", this = B_new, ref = B_ref)],
                           cmp[, .(FG_num, FG_name, ref_groups, metric = "P/B (/yr)", this = PB_new, ref = PB_ref)],
                           cmp[, .(FG_num, FG_name, ref_groups, metric = "Q/B (/yr)", this = QB_new, ref = QB_ref)]))
    long[, ratio := fifelse(is.finite(this) & is.finite(ref) & ref > 0, this / ref, NA_real_)]
    long[, flag := !is.na(ratio) & (ratio > 2 | ratio < 0.5)]
    fwrite(long[order(metric, FG_num)], file.path(csv_out_dir, paste0("reference_model_", mdl, "_comparison_REVIEW.csv")))
    if (length(unm)) fwrite(data.table(model = mdl, reference_group_not_matched = unm), file.path(csv_out_dir, paste0("reference_model_", mdl, "_unmatched_REVIEW.csv")))
    .add_summary_row(paste0("Reference model ", mdl, ": B, P/B, Q/B ratio outside 0.5-2"),
                     file.path(csv_out_dir, paste0("reference_model_", mdl, "_comparison_REVIEW.csv")), long[flag == TRUE, .N])
    message("[06_diagnostics.R] Reference model ", mdl, ": ", uniqueN(cmp$FG_num), " FG(s) compared (", length(no_counterpart),
            " of its groups have no counterpart in the crosswalk), ", long[flag == TRUE, .N],
            " value(s) outside 0.5-2x", if (length(unm)) paste0("; ", length(unm), " of its group(s) not matched to an FG (",
            paste(head(unm, 8), collapse = ", "), if (length(unm) > 8) ", ..." else "", ") - add a WMed_FG_num column") else "", ".")
    pd <- long[is.finite(this) & is.finite(ref) & this > 0 & ref > 0]
    if (!nrow(pd)) stop("no FG with values in both models")
    pd[, lab := paste(FG_num, FG_name)]
    lab_layer <- if (requireNamespace("ggrepel", quietly = TRUE))
      ggrepel::geom_text_repel(aes(label = lab), size = 2, max.overlaps = 25, min.segment.length = 0, segment.size = 0.2, show.legend = FALSE, seed = 1)
      else geom_text(aes(label = lab), size = 2, vjust = -0.6, show.legend = FALSE)
    ggplot(pd, aes(ref, this, colour = flag)) +
      geom_abline(slope = 1, intercept = 0, colour = "grey40") +
      geom_abline(slope = 1, intercept = log10(2), linetype = "dashed", colour = "grey70") +
      geom_abline(slope = 1, intercept = log10(0.5), linetype = "dashed", colour = "grey70") +
      geom_point(size = 1.8, alpha = 0.85) + lab_layer +
      scale_x_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver()) + scale_y_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver()) + facet_wrap(~ metric, scales = "free") +
      scale_colour_manual(values = c(`FALSE` = "grey30", `TRUE` = "firebrick"), labels = c(`FALSE` = "within 0.5-2x", `TRUE` = "outside 0.5-2x"), name = NULL) +
      labs(title = paste0("This model vs ", mdl, ": biomass, P/B and Q/B by FG"),
           subtitle = "Log scales. Line = equal values, dashed = 2x and 0.5x. Biomass is t/km2 of each model's own area (reference_model_*_comparison_REVIEW.csv)",
           x = paste(mdl, "(reference)"), y = "This model") +
      wm_theme(base_size = 8) + theme(legend.position = "bottom")
  }, error = function(e) { message("[06_diagnostics.R plot] reference model ", mdl, " skipped - ", conditionMessage(e)); NULL })
  if (!is.null(res)) validation_plots[[paste0("17_reference_model_", mdl)]] <<- res
})

## 20) F > 1: biomass too low or catch too high? For each FG with F > 1
## (F_above_1_REVIEW.csv), the evidence on each side:
##  biomass  - B of the other models (WMed 1995, reference models) and the F
##             our catch would give with their B:  F_ref = C / B_ref (median
##             of the references); the share of the FG's species the surveys
##             observe (biomass/fg_species_coverage.csv);
##  catch    - the share of the FG's catch that comes from records not
##             identified to species (NEI, genus or higher taxon split;
##             fisheries/catch_species_to_fg_REVIEW.csv);
##  country  - the country with the highest F_k = F x c_k / b_k
##             (F_by_country_REVIEW.csv) and whether its biomass is imputed.
## Suggestion (a guide, not a verdict):
##   F_ref <= 1                          -> biomass likely too low
##   else catch from non-species records >= 50 % -> catch possibly too high
##   else F_ref > 1 and our B >= 0.5 x theirs   -> catch likely too high for the biomass
##   else surveys observe < 50 % of its species   -> biomass likely underestimated (survey misses it)
##   else top country has imputed biomass -> biomass of that country uncertain
##   else                                 -> no clear sign; check both
f_diag <- tryCatch({
  if (is.null(f_hi) || !nrow(f_hi)) stop("no FG with F > 1")
  d <- f_hi[, .(FG_num, FG_name, F, B = Biomass_density_avg, C = Catch_density_avg)]
  refs <- list()
  if (exists("comparison_dt") && nrow(comparison_dt))
    refs[[1]] <- comparison_dt[metric == "Biomass" & is.finite(old_value) & old_value > 0, .(FG_num, source = "WMed 1995", B_ref = old_value)]
  for (f in list.files(csv_out_dir, "^reference_model_.*_comparison_REVIEW\\.csv$", full.names = TRUE)) {
    r <- fread(f)[grepl("^Biomass", metric) & is.finite(ref) & ref > 0]
    refs[[length(refs) + 1]] <- r[, .(FG_num, source = sub("^reference_model_(.*)_comparison_REVIEW\\.csv$", "\\1", basename(f)), B_ref = ref)]
  }
  rf <- rbindlist(refs, use.names = TRUE)
  rb <- if (nrow(rf)) rf[, .(B_ref_median = stats::median(B_ref), B_refs = paste(sprintf("%s %.3g", source, B_ref), collapse = "; ")), by = FG_num] else
    data.table(FG_num = integer(), B_ref_median = numeric(), B_refs = character())
  d <- merge(d, rb, by = "FG_num", all.x = TRUE)
  d[, `:=`(B_ratio_to_refs = B / B_ref_median, F_with_ref_B = C / B_ref_median)]
  cf <- file.path(out_dir, "biomass", "fg_species_coverage.csv")
  if (file.exists(cf)) {
    cv <- fread(cf)[, .(FG_num, survey_species_share = n_observed_survey / pmax(n_species_fg_file, 1))]
    d <- merge(d, cv, by = "FG_num", all.x = TRUE)
  } else d[, survey_species_share := NA_real_]
  sf <- file.path(out_dir, "fisheries", "catch_species_to_fg_REVIEW.csv")
  if (file.exists(sf)) {
    sp <- fread(sf)[!is.na(FG_num)]
    sp[, w := Catch * fifelse(is.na(Split_weight), 1, Split_weight)]
    sp[, indirect := grepl("nei_keyword|taxonomy_|fao_genus", match_method)]
    ci <- sp[, .(catch_non_species_share = sum(w[indirect], na.rm = TRUE) / sum(w, na.rm = TRUE),
                 main_non_species_record = { x <- .SD[indirect == TRUE][order(-w)]; if (nrow(x)) x$Species[1] else NA_character_ }), by = FG_num]
    d <- merge(d, ci, by = "FG_num", all.x = TRUE)
  } else d[, `:=`(catch_non_species_share = NA_real_, main_non_species_record = NA_character_)]
  kf <- file.path(csv_out_dir, "F_by_country_REVIEW.csv")
  if (file.exists(kf)) {
    k <- fread(kf)[is.finite(F_country)][order(-F_country)]
    k <- k[, .SD[1], by = FG_num][, .(FG_num, top_country = Country, top_country_F = F_country, top_country_catch_share = catch_share,
                                     top_country_imputed = grepl("imputed", note))]
    d <- merge(d, k, by = "FG_num", all.x = TRUE)
  } else d[, `:=`(top_country = NA_character_, top_country_F = NA_real_, top_country_catch_share = NA_real_, top_country_imputed = NA)]
  d[, suggestion := fcase(
    is.finite(F_with_ref_B) & F_with_ref_B <= 1, sprintf("Biomass likely too low: with the other models' biomass (median %.3g t/km2, %.0fx ours) F would be %.2f", B_ref_median, 1 / B_ratio_to_refs, F_with_ref_B),
    is.finite(catch_non_species_share) & catch_non_species_share >= 0.5, sprintf("Catch possibly too high: %.0f%% of its catch comes from records not identified to species (mainly '%s')", 100 * catch_non_species_share, main_non_species_record),
    is.finite(F_with_ref_B) & F_with_ref_B > 1 & is.finite(B_ratio_to_refs) & B_ratio_to_refs >= 0.5,
      sprintf("Catch likely too high for the biomass: our biomass is close to the other models' (%.2fx) and even with theirs F would be %.2f", B_ratio_to_refs, F_with_ref_B),
    is.finite(survey_species_share) & survey_species_share < 0.5, sprintf("Biomass likely underestimated: the surveys observe %.0f%% of its species", 100 * survey_species_share),
    top_country_imputed %in% TRUE, sprintf("Biomass of %s uncertain: %.0f%% of the catch, no MEDITS there (biomass imputed); F there %.1f", top_country, 100 * top_country_catch_share, top_country_F),
    default = "No clear sign from the data at hand: check both biomass and catch")]
  d[!is.na(top_country) & !grepl("^Biomass of", suggestion), suggestion := paste0(suggestion, sprintf(". Highest F by country: %s (%.1f, %.0f%% of the catch%s)",
      top_country, top_country_F, 100 * top_country_catch_share, fifelse(top_country_imputed %in% TRUE, ", biomass imputed", "")))]
  setorder(d, -F)
  fwrite(d, file.path(csv_out_dir, "F_above_1_diagnosis_REVIEW.csv"))
  message("[06_diagnostics.R] F > 1 diagnosis (F_above_1_diagnosis_REVIEW.csv):\n",
          paste(sprintf("  %s (F %.2f): %s", d$FG_name, d$F, d$suggestion), collapse = "\n"))
  d
}, error = function(e) { message("[06_diagnostics.R] F > 1 diagnosis skipped - ", conditionMessage(e)); NULL })
validation_plots[["12c_F_above_1_diagnosis"]] <- tryCatch({
  if (is.null(f_diag)) stop("no diagnosis")
  plot_text_list(sprintf("%s (F = %.2f): %s", f_diag$FG_name, f_diag$F, f_diag$suggestion),
                 title = "FGs with F > 1: biomass too low or catch too high?",
                 subtitle = "Evidence: other models' biomass, survey coverage of the FG's species, catch not identified to species, F by country (F_above_1_diagnosis_REVIEW.csv)")
}, error = function(e) { message("[06_diagnostics.R plot] F > 1 diagnosis page skipped - ", conditionMessage(e)); NULL })

## 19) The PREBAL outliers next to other models: every FG x metric flagged
## by PREBAL (|residual| > 2 SD, prebal_REVIEW.csv) with the value of
## the 1995 Western Med model (comparison_dt), each reference model
## (reference_model_*_comparison_REVIEW.csv, e.g. the NW Med model) and
## EcoBase (pbqb-traits/Ecobase.csv: mean P/B and Q/B of the EwE models
## matched to the FG; no biomass there). Helps tell an outlier that the
## other models share (the group is like that) from one only this model has.
validation_plots[["15b_prebal_outliers_vs_other_models"]] <- tryCatch({
  if (is.null(prebal) || !prebal$long[flag == TRUE, .N]) stop("no PREBAL outliers")
  fl <- prebal$long[flag == TRUE, .(FG_num, FG_name, metric = as.character(metric), value)]
  src <- list(fl[, .(FG_num, FG_name, metric, source = "This model", value, note = NA_character_)])
  if (exists("comparison_dt") && nrow(comparison_dt)) {
    o <- comparison_dt[metric %in% c("Biomass", "PB", "QB") & is.finite(old_value) & old_value > 0,
                       .(FG_num, metric = fifelse(metric == "Biomass", "B", metric), source = "WMed 1995 model", value = old_value, note = Old_FG_name)]
    src[[2]] <- merge(fl[, .(FG_num, FG_name, metric)], o, by = c("FG_num", "metric"))
  }
  for (f in list.files(csv_out_dir, "^reference_model_.*_comparison_REVIEW\\.csv$", full.names = TRUE)) {
    r <- fread(f); mdl <- sub("^reference_model_(.*)_comparison_REVIEW\\.csv$", "\\1", basename(f))
    r[, metric := fcase(grepl("^Biomass", metric), "B", grepl("^P/B", metric), "PB", grepl("^Q/B", metric), "QB")]
    r <- r[is.finite(ref) & ref > 0, .(FG_num, metric, source = mdl, value = ref, note = ref_groups)]
    src[[length(src) + 1]] <- merge(fl[, .(FG_num, FG_name, metric)], r, by = c("FG_num", "metric"))
  }
  ef <- file.path(out_dir, "pbqb-traits", "Ecobase.csv")
  if (file.exists(ef)) {
    e <- fread(ef)
    if (all(c("FG_num", "PB_ecobase", "QB_ecobase") %in% names(e))) {
      e <- rbindlist(list(e[is.finite(PB_ecobase) & PB_ecobase > 0, .(FG_num, metric = "PB", value = PB_ecobase, n = n_ecobase_models)],
                          e[is.finite(QB_ecobase) & QB_ecobase > 0, .(FG_num, metric = "QB", value = QB_ecobase, n = n_ecobase_models)]))
      e[, `:=`(source = "EcoBase (mean)", note = paste(n, "EwE model(s)"))][, n := NULL]
      src[[length(src) + 1]] <- merge(fl[, .(FG_num, FG_name, metric)], e, by = c("FG_num", "metric"))
    }
  }
  all_src <- rbindlist(src, use.names = TRUE, fill = TRUE)
  ours <- fl[, .(FG_num, metric, this = value)]
  all_src <- merge(all_src, ours, by = c("FG_num", "metric"))
  all_src[, ratio_this_to_source := fifelse(source == "This model", NA_real_, this / value)]
  fwrite(all_src[order(metric, FG_num, source != "This model", source)], file.path(csv_out_dir, "prebal_outliers_vs_other_models_REVIEW.csv"))
  n_ref <- all_src[source != "This model", uniqueN(paste(FG_num, metric))]
  message("[06_diagnostics.R] PREBAL outliers vs other models: ", fl[, .N], " FG x metric flagged, ", n_ref,
          " with a value in at least one other model (prebal_outliers_vs_other_models_REVIEW.csv).")
  labs_map <- c(B = "Biomass (t/km2)", PB = "P/B (1/year)", QB = "Q/B (1/year)")
  pd <- copy(all_src)[, panel := factor(labs_map[metric], levels = labs_map)]
  pd[, row := paste(FG_num, FG_name)]
  pd[, row := factor(row, levels = rev(unique(row[order(FG_num)])))]
  srcs <- unique(pd$source); pal <- c("This model" = "firebrick", "WMed 1995 model" = "grey30", "EcoBase (mean)" = "#1b7f9e")
  other <- setdiff(srcs, names(pal)); pal <- c(pal, stats::setNames(c("#E69F00", "#009E73", "#CC79A7", "#56B4E9")[seq_along(other)], other))
  ggplot(pd, aes(value, row, colour = source, shape = source == "This model")) +
    geom_line(aes(group = row), colour = "grey80") +
    geom_point(size = 2.4, alpha = 0.9) +
    scale_x_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver()) + facet_wrap(~ panel, scales = "free", ncol = 3) +
    scale_colour_manual(values = pal, name = NULL) + scale_shape_manual(values = c(`TRUE` = 17, `FALSE` = 16), guide = "none") +
    labs(title = "PREBAL outliers: this model's value next to other models",
         subtitle = "Groups > 2 SD from the PREBAL line. Close to the others = the group is like that; far from all of them = check the value (prebal_outliers_vs_other_models_REVIEW.csv)",
         x = NULL, y = NULL) +
    wm_theme(base_size = 8) + theme(legend.position = "bottom")
}, error = function(e) { message("[06_diagnostics.R plot] PREBAL outliers vs other models skipped - ", conditionMessage(e)); NULL })

## 21) Multistanza groups next to the other models: for every stanza FG
## (pbqb-traits/multistanza_parameters.csv, from 01 and 03), this
## model's B, P/B and Q/B, the alternative biomass sources (MEDITS/MEDIAS
## survey and stock assessment) and Z per stanza (EwE: Z = P/B), next to
## the 1995 Western Med model (comparison_dt), each reference model
## (reference_model_*_comparison_REVIEW.csv, e.g. the NW Med model) and
## EcoBase (mean P/B, Q/B). Output: multistanza_vs_other_models_REVIEW.csv.
validation_plots[["15c_multistanza_vs_other_models"]] <- tryCatch({
  msf <- c(file.path(out_dir, "pbqb-traits", "multistanza_parameters.csv"), file.path(out_dir, "biomass", "multistanza_parameters_REVIEW.csv"))
  msf <- msf[file.exists(msf)][1]
  if (is.na(msf)) stop("no multistanza_parameters.csv (no juvenile/adult FG pair, or 01/03 not rerun)")
  ms <- fread(msf)[is.finite(FG_num)]
  if (!nrow(ms)) stop("no stanza FG in ", basename(msf))
  fgs <- ms[, .(FG_num = as.integer(FG_num), FG_name, Species, Stanza)]
  nb <- read_sheet_safe("Ecopath_B", c("FG_num", "Biomass"))
  npq <- read_sheet_safe("Ecopath_PBQB", c("FG_num", "PB_FG", "QB_FG"))
  this <- rbindlist(list(
    if (!is.null(nb)) nb[, .(FG_num = as.integer(FG_num), metric = "B", value = suppressWarnings(as.numeric(Biomass)))],
    if (!is.null(npq)) npq[, .(FG_num = as.integer(FG_num), metric = "PB", value = suppressWarnings(as.numeric(PB_FG)))],
    if (!is.null(npq)) npq[, .(FG_num = as.integer(FG_num), metric = "QB", value = suppressWarnings(as.numeric(QB_FG)))]))
  src <- list(this[FG_num %in% fgs$FG_num][, `:=`(source = "This model", note = NA_character_)])
  alt <- function(col, metric, lab, note_col = NULL) if (col %in% names(ms))
    ms[is.finite(get(col)) & get(col) > 0, .(FG_num = as.integer(FG_num), metric = metric, value = get(col), source = lab,
                                             note = if (!is.null(note_col) && note_col %in% names(ms)) as.character(get(note_col)) else NA_character_)]
  src <- c(src, list(alt("B_survey_t_km2", "B", "This model: survey (MEDITS/MEDIAS)", "B_survey_source"),
                     alt("B_assessment_t_km2", "B", "This model: stock assessment", "Assessment"),
                     alt("Z", "PB", "This model: Z per stanza", "Z_source")))
  if (exists("comparison_dt") && nrow(comparison_dt))
    src[[length(src) + 1]] <- comparison_dt[FG_num %in% fgs$FG_num & metric %in% c("Biomass", "PB", "QB") & is.finite(old_value) & old_value > 0,
      .(FG_num = as.integer(FG_num), metric = fifelse(metric == "Biomass", "B", metric), value = old_value, source = "WMed 1995 model", note = Old_FG_name)]
  for (f in list.files(csv_out_dir, "^reference_model_.*_comparison_REVIEW\\.csv$", full.names = TRUE)) {
    r <- fread(f); mdl <- sub("^reference_model_(.*)_comparison_REVIEW\\.csv$", "\\1", basename(f))
    r[, metric := fcase(grepl("^Biomass", metric), "B", grepl("^P/B", metric), "PB", grepl("^Q/B", metric), "QB")]
    src[[length(src) + 1]] <- r[FG_num %in% fgs$FG_num & is.finite(ref) & ref > 0, .(FG_num = as.integer(FG_num), metric, value = ref, source = mdl, note = ref_groups)]
  }
  ef <- file.path(out_dir, "pbqb-traits", "Ecobase.csv")
  if (file.exists(ef)) {
    e <- fread(ef)
    if (all(c("FG_num", "PB_ecobase", "QB_ecobase") %in% names(e)))
      src[[length(src) + 1]] <- rbindlist(list(
        e[FG_num %in% fgs$FG_num & is.finite(PB_ecobase) & PB_ecobase > 0, .(FG_num = as.integer(FG_num), metric = "PB", value = PB_ecobase)],
        e[FG_num %in% fgs$FG_num & is.finite(QB_ecobase) & QB_ecobase > 0, .(FG_num = as.integer(FG_num), metric = "QB", value = QB_ecobase)]))[
          , `:=`(source = "EcoBase (mean)", note = NA_character_)]
  }
  all_src <- merge(rbindlist(src, use.names = TRUE, fill = TRUE)[is.finite(value)], fgs, by = "FG_num")
  all_src <- merge(all_src, this[, .(FG_num, metric, this = value)], by = c("FG_num", "metric"), all.x = TRUE)
  all_src[, ratio_this_to_source := fifelse(source == "This model", NA_real_, this / value)]
  all_src[, flag := source != "This model" & !grepl("^This model:", source) & is.finite(ratio_this_to_source) &
                    (ratio_this_to_source > 2 | ratio_this_to_source < 0.5)]
  setcolorder(all_src, c("Species", "Stanza", "FG_num", "FG_name", "metric", "source", "value", "this", "ratio_this_to_source", "flag", "note"))
  fwrite(all_src[order(Species, FG_num, metric, source != "This model", source)], file.path(csv_out_dir, "multistanza_vs_other_models_REVIEW.csv"))
  .add_summary_row("Multistanza groups: B, P/B, Q/B outside 0.5-2x of another model",
                   file.path(csv_out_dir, "multistanza_vs_other_models_REVIEW.csv"), all_src[flag == TRUE, .N])
  message("[06_diagnostics.R] Multistanza groups vs other models: ", uniqueN(fgs$FG_num), " stanza FG(s), ",
          all_src[!grepl("^This model", source), uniqueN(source)], " other model(s); ", all_src[flag == TRUE, .N],
          " value(s) outside 0.5-2x (multistanza_vs_other_models_REVIEW.csv).")
  labs_map <- c(B = "Biomass (t/km2)", PB = "P/B or Z (1/year)", QB = "Q/B (1/year)")
  pd <- copy(all_src)[, panel := factor(labs_map[metric], levels = labs_map)]
  pd[, row := factor(paste(FG_num, FG_name), levels = rev(unique(paste(FG_num, FG_name)[order(FG_num)])))]
  pal <- c("This model" = "firebrick", "This model: survey (MEDITS/MEDIAS)" = "#F4A582", "This model: stock assessment" = "#762A83",
           "This model: Z per stanza" = "#D6604D", "WMed 1995 model" = "grey30", "EcoBase (mean)" = "#1b7f9e")
  other <- setdiff(unique(pd$source), names(pal))
  pal <- c(pal, stats::setNames(c("#E69F00", "#009E73", "#CC79A7", "#56B4E9")[seq_along(other)], other))
  pal <- pal[names(pal) %in% unique(pd$source)]
  ggplot(pd, aes(value, row, colour = source, shape = grepl("^This model", source))) +
    geom_line(aes(group = row), colour = "grey80") +
    geom_point(size = 2.6, alpha = 0.9) +
    scale_x_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver()) + facet_wrap(~ panel, scales = "free_x", ncol = 3) +
    scale_colour_manual(values = pal, name = NULL) + scale_shape_manual(values = c(`TRUE` = 17, `FALSE` = 16), guide = "none") +
    guides(colour = guide_legend(nrow = 2)) +
    labs(title = "Multistanza groups: this model next to the 1995 Western Med model, the reference models and EcoBase",
         subtitle = "Triangles = this model (Ecopath input and the alternative sources: survey, stock assessment, Z per stanza); circles = other models (multistanza_vs_other_models_REVIEW.csv)",
         x = NULL, y = NULL) +
    wm_theme(base_size = 8) + theme(legend.position = "bottom")
}, error = function(e) { message("[06_diagnostics.R plot] Multistanza groups vs other models skipped - ", conditionMessage(e)); NULL })

## 22) All models side by side: every FG with a value in at least one
## other model - this model, the 1995 Western Med model (comparison_dt;
## old groups split in 2026, e.g. European hake -> juv. + adult, are
## compared as the sum of the new FGs), each reference model
## (reference_model_*_comparison_REVIEW.csv, e.g. the NW Med model) and
## EcoBase (P/B, Q/B). Biomass: the 1995 model on the new model area
## (same total tonnes, as in biomass_vs_old_model_by_fg), the reference
## models as published (t/km2 of their own area). Output: all_models_comparison_REVIEW.csv (one row per FG x
## metric, one column per model) and the page 15d_all_models_comparison.png.
all_models_cmp <- tryCatch({
  labs_map <- c(B = "Biomass (t/km2)", PB = "P/B (1/year)", QB = "Q/B (1/year)")
  src <- list()
  if (exists("comparison_dt") && nrow(comparison_dt)) {
    cd <- comparison_dt[metric %in% c("Biomass", "PB", "QB")][, metric := fifelse(metric == "Biomass", "B", metric)]
    src[[1]] <- cd[is.finite(new_value), .(FG_num, FG_name, metric, source = "This model", value = new_value, note = NA_character_)]
    if (!"old_value_on_new_area" %in% names(cd)) cd[, old_value_on_new_area := NA_real_]
    cd[, old_v := fifelse(metric == "B" & is.finite(old_value_on_new_area), old_value_on_new_area, old_value)]   # B: same total tonnes on the new area
    src[[2]] <- cd[is.finite(old_v) & old_v > 0, .(FG_num, FG_name, metric, source = "WMed 1995 model", value = old_v, note = Old_FG_name)]
  }
  for (f in list.files(csv_out_dir, "^reference_model_.*_comparison_REVIEW\\.csv$", full.names = TRUE)) {
    r <- fread(f); mdl <- sub("^reference_model_(.*)_comparison_REVIEW\\.csv$", "\\1", basename(f))
    r[, metric := fcase(grepl("^Biomass", metric), "B", grepl("^P/B", metric), "PB", grepl("^Q/B", metric), "QB")]
    src[[length(src) + 1]] <- r[is.finite(this), .(FG_num, FG_name, metric, source = "This model", value = this, note = NA_character_)]
    src[[length(src) + 1]] <- r[is.finite(ref) & ref > 0, .(FG_num, FG_name, metric, source = mdl, value = ref, note = ref_groups)]
  }
  ef <- file.path(out_dir, "pbqb-traits", "Ecobase.csv")
  if (file.exists(ef)) {
    e <- fread(ef)
    if (all(c("FG_num", "PB_ecobase", "QB_ecobase") %in% names(e)))
      src[[length(src) + 1]] <- rbindlist(list(
        e[is.finite(PB_ecobase) & PB_ecobase > 0, .(FG_num, metric = "PB", value = PB_ecobase)],
        e[is.finite(QB_ecobase) & QB_ecobase > 0, .(FG_num, metric = "QB", value = QB_ecobase)]))[
          , `:=`(source = "EcoBase (mean)", note = NA_character_)]
  }
  if (!length(src)) stop("no 1995 model comparison, reference model or EcoBase table")
  al <- rbindlist(src, use.names = TRUE, fill = TRUE)
  al <- unique(al, by = c("FG_num", "metric", "source"))
  nm <- unique(al[!is.na(FG_name), .(FG_num, FG_name)], by = "FG_num")
  al <- merge(al[, !"FG_name"], nm, by = "FG_num", all.x = TRUE)
  this <- al[source == "This model", .(FG_num, metric, this = value)]
  oth <- al[source != "This model" & is.finite(value) & value > 0]
  oth <- merge(oth, this, by = c("FG_num", "metric"), all.x = TRUE)
  if (!nrow(oth)) stop("no FG with a value in another model")
  oth[, ratio := fifelse(is.finite(this) & this > 0, this / value, NA_real_)]
  keyf <- unique(oth[, .(FG_num, metric)])
  pd <- merge(al, keyf, by = c("FG_num", "metric"))
  st <- oth[, .(n_other_models = .N, other_min = min(value), other_max = max(value),
                ratio_to_other_median = this[1] / stats::median(value)), by = .(FG_num, metric)]
  st[, flag := is.finite(ratio_to_other_median) & (ratio_to_other_median > 2 | ratio_to_other_median < 0.5)]
  wide <- dcast(pd, FG_num + FG_name + metric ~ source, value.var = "value")
  wide <- merge(wide, st, by = c("FG_num", "metric"), all.x = TRUE)
  notes <- dcast(oth[!is.na(note) & nzchar(note)], FG_num + metric ~ paste0(source, " groups"), value.var = "note")
  if (nrow(notes)) wide <- merge(wide, notes, by = c("FG_num", "metric"), all.x = TRUE)
  setorder(wide, metric, FG_num)
  fwrite(wide, file.path(csv_out_dir, "all_models_comparison_REVIEW.csv"))
  .add_summary_row("All models: B, P/B, Q/B outside 0.5-2x of the other models' median",
                   file.path(csv_out_dir, "all_models_comparison_REVIEW.csv"), st[flag == TRUE, .N])
  message("[06_diagnostics.R] All models side by side: ", uniqueN(keyf$FG_num), " FG(s) with a value in at least one other model (",
          paste(setdiff(unique(pd$source), "This model"), collapse = ", "), "); ", st[flag == TRUE, .N],
          " FG x metric outside 0.5-2x of the other models' median (all_models_comparison_REVIEW.csv).")
  list(oth = oth, labs_map = labs_map)
}, error = function(e) { message("[06_diagnostics.R plot] All models side by side skipped - ", conditionMessage(e)); NULL })
## Point plot per metric (same layout as biomass_vs_old_model_by_fg):
## one row per FG, the new pipeline and each other model as points on a
## log axis, their values printed on the right, then the change of the
## new pipeline against each model ((new - other) / other): red = new
## pipeline higher, blue = lower, bold = outside 0.5-2x.
.all_models_pair_plot <- function(oth, m, title, xlab) {
  pd <- oth[metric == m & source != "EcoBase (mean)" & is.finite(value) & value > 0]   # the three models; EcoBase stays in the CSV
  pd <- pd[!grepl("detritus|discard", FG_name, ignore.case = TRUE)]
  if (!nrow(pd)) return(NULL)
  short <- function(x) { y <- trimws(sub("[[:space:]_-]*(Model|model|Basic input).*$", "", x)); ifelse(x == "WMed 1995 model", "WMed 1995", ifelse(nzchar(y), y, x)) }
  srcs <- c("WMed 1995 model", sort(setdiff(unique(pd$source), "WMed 1995 model"))); srcs <- srcs[srcs %in% unique(pd$source)]
  pd[, src := factor(short(source), levels = short(srcs))]
  pd[, row := paste0(ifelse(FG_num < 0, "(sum) ", paste0(FG_num, " ")), FG_name)]
  lv <- rev(unique(pd[order(FG_num < 0, abs(FG_num)), row]))
  pd[, row := factor(row, levels = lv)]
  own <- unique(pd[is.finite(this) & this > 0, .(row, this)], by = "row")
  .fv <- function(x) ifelse(is.na(x), "", ifelse(x >= 100, sprintf("%.0f", x), ifelse(x >= 1, sprintf("%.2f", x), ifelse(x >= 0.001, sprintf("%.2g", x), sprintf("%.1e", x)))))
  pd[, r := this / value]
  pd[, pct_lab := ifelse(!is.finite(r), "", ifelse(r >= 10, paste0("x", signif(r, 2)), ifelse(r <= 0.1, paste0("1/", signif(1 / r, 2)),   # 10x or more either way: as a factor
                                                    paste0(ifelse(r > 1, "+", ""), round(100 * (r - 1)), "%"))))]
  pd[, dir := ifelse(!is.finite(r), "none", ifelse(r > 1, "higher", "lower"))]
  pd[, out := is.finite(r) & (r > VALIDATION_RATIO_HIGH | r < VALIDATION_RATIO_LOW)]
  k <- length(srcs)
  hdr <- c("New", short(srcs), paste0("vs ", short(srcs)))
  pal_pts <- c("New pipeline" = "firebrick", stats::setNames(c("grey35", "#E69F00", "#009E73", "#CC79A7")[seq_len(k)], short(srcs)))
  pts <- rbindlist(list(own[, .(row, v = this, who = "New pipeline")], pd[, .(row, v = value, who = as.character(src))]))
  seg <- merge(pd[, .(row, value, src)], own, by = "row")
  vals <- rbindlist(list(own[, .(row, col = hdr[1], lab = .fv(this), colr = "New pipeline", ff = "plain")],
                         pd[, .(row, col = hdr[1 + as.integer(src)], lab = .fv(value), colr = as.character(src), ff = "plain")],
                         pd[, .(row, col = hdr[1 + k + as.integer(src)], lab = pct_lab, colr = dir, ff = ifelse(out, "bold", "plain"))]))
  vals[, col := factor(col, levels = hdr)]
  n_out <- pd[out == TRUE, .N]
  cols <- c(pal_pts, higher = "#b2182b", lower = "#2166ac", none = "grey50")
  ## left: the points (log axis); right: a table with the values and the
  ## changes - separate panels so the text columns never squeeze the axis
  p_pts <- ggplot() +
    scale_y_discrete(limits = lv, labels = function(x) ifelse(nchar(x) > 48, paste0(substr(x, 1, 46), "..."), x)) +
    geom_segment(data = seg, aes(x = value, xend = this, y = row, yend = row), colour = "grey80", linewidth = 0.4) +
    geom_point(data = pts, aes(v, row, colour = who, shape = who == "New pipeline"), size = 1.6) +
    scale_x_log10(labels = function(x) format(x, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)) +
    scale_colour_manual(values = cols, breaks = names(pal_pts), name = NULL) +
    scale_shape_manual(values = c(`TRUE` = 17, `FALSE` = 16), guide = "none") +
    labs(x = xlab, y = NULL) +
    wm_theme(base_size = 8) + theme(legend.position = "top", panel.grid.minor = element_blank(), axis.text.y = element_text(size = 7))
  p_tab <- ggplot(vals, aes(col, row)) +
    geom_text(aes(label = lab, colour = colr, fontface = ff), size = 2.2) +
    scale_y_discrete(limits = lv) + scale_x_discrete(position = "top", drop = FALSE) +
    scale_colour_manual(values = cols, guide = "none") +
    labs(x = NULL, y = NULL) +
    wm_theme(base_size = 8) +
    theme(axis.text.y = element_blank(), panel.grid = element_blank(), axis.text.x.top = element_text(face = "bold", size = 7.5),
          plot.margin = margin(t = 22, r = 4, b = 5, l = 0))
  patchwork::wrap_plots(p_pts, p_tab, nrow = 1, widths = c(1.15, 0.45 * (1 + 2 * k) / 3)) +
    patchwork::plot_annotation(title = title,
      subtitle = paste0("Table: the values, then the change of the new pipeline against each model, (new - other) / other (x10 or 1/10 and beyond as a factor); red = new pipeline higher,",
                        " blue = lower, bold = outside ", VALIDATION_RATIO_LOW, "-", VALIDATION_RATIO_HIGH, "x (", n_out, ").",
                        if (m == "B") "\nBiomass in t/km2: the 1995 model on the new model area (same total tonnes), the other models as published." else "",
                        "\n(sum) = an old group split in 2026, compared with the sum of the new FGs. Table: all_models_comparison_REVIEW.csv"),
      theme = theme(plot.title = element_text(size = 11, face = "bold"), plot.subtitle = element_text(size = 8)))
}
if (!is.null(all_models_cmp)) for (.m in c("B", "PB", "QB")) {
  .ttl <- c(B = "Biomass", PB = "P/B", QB = "Q/B")[[.m]]
  validation_plots[[paste0("15d_all_models_", .m)]] <- tryCatch(
    .all_models_pair_plot(all_models_cmp$oth, .m, paste0(.ttl, ": new pipeline vs the 1995 Western Med model and the NW Med model, by FG"),
                          paste0(all_models_cmp$labs_map[[.m]], ", log scale")),
    error = function(e) { message("[06_diagnostics.R plot] All models comparison (", .m, ") skipped - ", conditionMessage(e)); NULL })
}


validation_plots <- c(list("01_old_vs_new_comparison" = p_comparison), validation_plots)
validation_plots <- validation_plots[!sapply(validation_plots, is.null)]

## =================================================================
## STEP C0: the PB/QB/F/method-comparison validation plots - moved here
## from 03_pbqb-traits.R (per project decision: "some of the plots can
## be moved on validation code and save the plots on validation
## subfolders"). Built directly from the CSVs 03_pbqb-traits.R already
## writes to out_dir/pbqb-traits (species_pb_qb_by_taxon_group.csv,
## fg_pb_qb_weighted.csv / fg_pb_qb_weighted_with_F.csv,
## PQ_ratio_by_fg_REVIEW.csv - STEP B above already indexes the last
## one), not from in-memory objects, since this script runs as its own
## step after 03_pbqb-traits.R has already finished. Every PNG is saved
## into plot_dir (out_dir/plots/validation) under the same filename the
## embed step right below expects, so that step needs no change.
## =================================================================
PBQB_CSV_DIR <- file.path(out_dir, "pbqb-traits")
species_pb_qb_path <- file.path(PBQB_CSV_DIR, "species_pb_qb_by_taxon_group.csv")
fg_pb_qb_with_f_path <- file.path(PBQB_CSV_DIR, "fg_pb_qb_weighted_with_F.csv")
fg_pb_qb_path <- file.path(PBQB_CSV_DIR, "fg_pb_qb_weighted.csv")

if (!file.exists(species_pb_qb_path) || !(file.exists(fg_pb_qb_with_f_path) || file.exists(fg_pb_qb_path))) {
  message("[06_diagnostics.R] Skipping PB/QB/F validation plots - species_pb_qb_by_taxon_group.csv and/or",
          " fg_pb_qb_weighted*.csv not found in ", PBQB_CSV_DIR, " (run 03_pbqb-traits.R first).")
} else {
  results_pb_qb <- fread(species_pb_qb_path)
  ## fg_pb_qb_weighted_with_F.csv (has F_FG) is preferred over the plain
  ## fg_pb_qb_weighted.csv - it only exists when FG_YIELD_SOURCE ==
  ## "fg_catch_csv" was set, same conditional 03_pbqb-traits.R itself uses.
  fg_weighted_pb_qb <- fread(if (file.exists(fg_pb_qb_with_f_path)) fg_pb_qb_with_f_path else fg_pb_qb_path)
  
  ## --- FG-level PB vs QB scatter (fg_pb_qb_scatter.png) - lets a -------
  ## --- reviewer see every FG's final PB_FG/QB_FG position at a glance, -
  ## --- colored by dominant dispatch group, sized by FG biomass. --------
  p_fg_pb_qb <- tryCatch({
    dg_by_fg <- results_pb_qb[!is.na(dispatch_group), .(Biomass_dg = sum(Biomass, na.rm = TRUE)), by = .(FG, dispatch_group)]
    dg_dominant <- dg_by_fg[dg_by_fg[, .I[which.max(Biomass_dg)], by = FG]$V1][, .(FG, dispatch_group)]
    d <- merge(fg_weighted_pb_qb, dg_dominant, by = "FG", all.x = TRUE)
    d <- d[!is.na(PB_FG) & !is.na(QB_FG)]
    if (nrow(d) == 0) stop("no FG has both PB_FG and QB_FG")
    label_layer <- if (requireNamespace("ggrepel", quietly = TRUE)) {
      ggrepel::geom_text_repel(aes(label = FG_name), size = 2.2, max.overlaps = 15, show.legend = FALSE)
    } else {
      geom_text(aes(label = FG_name), size = 2.2, vjust = -0.6, show.legend = FALSE)
    }
    ggplot(d, aes(x = PB_FG, y = QB_FG, color = dispatch_group, size = Biomass_FG)) +
      geom_point(alpha = 0.75) +
      label_layer +
      scale_size_continuous(guide = "none") +
      labs(title = "PB vs. QB by functional group", subtitle = "Point size = FG biomass; color = dominant dispatch group (fish/mammal/seabird/invertebrate)",
           x = "PB_FG (/year)", y = "QB_FG (/year)", color = NULL) +
      wm_theme(base_size = 8) + theme(legend.position = "bottom")
  }, error = function(e) { message("[06_diagnostics.R plot] FG PB/QB scatter skipped - ", conditionMessage(e)); NULL })
  if (!is.null(p_fg_pb_qb)) ggsave(file.path(plot_dir, "fg_pb_qb_scatter.png"), p_fg_pb_qb, width = 11, height = 9, dpi = PLOT_DPI, bg = "white")
  
  ## --- Fishing mortality (F) by FG (F_by_fg.png). F isn't one single ---
  ## --- column: a fish FG with at least one species carrying a real -----
  ## --- per-species Fmort has F already folded into PB_FG upstream; -----
  ## --- every other FG relies on fg_weighted's own F_FG (Yield_FG / -----
  ## --- Biomass_FG). Combined into one F_for_plot per FG. ----------------
  ## F is evaluated at FG level: F_f = (mean C_f / A_model) / B_f, 1994-1996,
  ## from 02_fisheries.R's F_by_fg.csv (B_f = final Ecopath_B). FGs with no
  ## catch or F = 0 (e.g. Posidonia, phytoplankton) are not plotted.
  p_f_by_fg <- tryCatch({
    f_path <- file.path(out_dir, "fisheries", "F_by_fg.csv")
    if (!file.exists(f_path)) stop("F_by_fg.csv not found - run 02_fisheries.R first")
    f_dt <- fread(f_path)[!is.na(F) & F > 0]
    if (nrow(f_dt) == 0) stop("no FG with F > 0 in F_by_fg.csv")
    f_dt[, FG_label := paste0(as.integer(FG_num), "_", FG_name)]
    f_dt <- f_dt[order(F)]
    f_dt[, FG_label := factor(FG_label, levels = FG_label)]
    f_dt[, F_class := fcase(F > 1, "F > 1 (check)", F > 0.5, "0.5 < F <= 1", default = "F <= 0.5")]
    ggplot(f_dt, aes(x = F, y = FG_label, fill = F_class)) +
      geom_col() +
      geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
      scale_fill_manual(values = c("F > 1 (check)" = "firebrick", "0.5 < F <= 1" = "darkorange", "F <= 0.5" = "grey50")) +
      labs(title = "Fishing mortality (F) by functional group, 1994-1996",
           subtitle = "F = (mean catch / model area) / Ecopath_B, FG level (02_fisheries.R F_by_fg.csv); FGs with F = 0 not shown",
           x = expression(F~(year^-1)), y = NULL, fill = NULL) +
      wm_theme(base_size = 7) + theme(legend.position = "bottom")
  }, error = function(e) { message("[06_diagnostics.R plot] F by FG skipped - ", conditionMessage(e)); NULL })
  if (!is.null(p_f_by_fg)) {
    ggsave(file.path(plot_dir, "F_by_fg.png"), p_f_by_fg,
           width = 10, height = max(8, 0.16 * nrow(p_f_by_fg$data)), dpi = PLOT_DPI, bg = "white", limitsize = FALSE)
  }
  
  ## --- P/Q ratio (PQ_ratio_by_fg.png), from the REVIEW csv -------------
  ## --- 03_pbqb-traits.R already writes (STEP B above already indexes ---
  ## --- it as a row count; this reads the same file back and plots it). -
  p_pq_ratio <- tryCatch({
    pq_path <- file.path(PBQB_CSV_DIR, "PQ_ratio_by_fg_REVIEW.csv")
    if (!file.exists(pq_path)) stop("PQ_ratio_by_fg_REVIEW.csv not found")
    pq_dt <- fread(pq_path)
    if (nrow(pq_dt) == 0) stop("PQ_ratio_by_fg_REVIEW.csv is empty")
    pq_dt[, FG_label := paste0(as.integer(FG), "_", FG_name)]
    pq_dt <- pq_dt[order(-PQ_ratio)]
    pq_dt[, FG_label := factor(FG_label, levels = FG_label)]
    ggplot(pq_dt, aes(x = PQ_ratio, y = reorder(FG_label, PQ_ratio), color = flag)) +
      geom_point(size = 2) +
      geom_vline(xintercept = c(0.05, 0.3), linetype = "dashed", colour = "grey40") +
      scale_color_manual(values = c("Within typical range" = "grey30", "Outside typical 0.05-0.3 range" = "firebrick")) +
      labs(title = "P/Q ratio (PB_FG / QB_FG) by functional group",
           subtitle = "Dashed lines = typical 0.05-0.3 review band, not a hard cutoff",
           x = "P/Q", y = NULL, color = NULL) +
      wm_theme(base_size = 7) + theme(legend.position = "bottom")
  }, error = function(e) { message("[06_diagnostics.R plot] P/Q ratio skipped - ", conditionMessage(e)); NULL })
  if (!is.null(p_pq_ratio)) {
    ggsave(file.path(plot_dir, "PQ_ratio_by_fg.png"), p_pq_ratio,
           width = 10, height = max(8, 0.16 * nrow(p_pq_ratio$data)), dpi = PLOT_DPI, bg = "white", limitsize = FALSE)
  }
  
  ## --- Fish PB/QB method-comparison plots (fish only - the group with --
  ## --- the most independent methods: 6 for PB, 4 for QB). One point ----
  ## --- per method per species, faceted by FG, chosen method -----------
  ## --- highlighted distinctly from the rest. ----------------------------
  fish_results <- results_pb_qb[dispatch_group == "fish"]
  if (nrow(fish_results) == 0) {
    message("[06_diagnostics.R plot] fish PB/QB method comparison skipped - no dispatch_group == 'fish' rows in species_pb_qb_by_taxon_group.csv")
  } else {
    fish_results[, FG_label := paste0(FG, "_", FG_name)]
    fish_fg_label_order <- unique(fish_results[, .(FG, FG_label)])[order(FG)]$FG_label
    
    pb_cols <- intersect(c("PB_Pauly_1980", "PB_FishLife_2023", "PB_Gascuel_2008", "PB_Hoenig_1983", "PB_Then_2015", "PB_AlversonCarney_1975"), names(fish_results))
    fish_pb_long <- melt(fish_results[, c("Species", "FG_label", "PB_method", ..pb_cols)],
                         id.vars = c("Species", "FG_label", "PB_method"), variable.name = "method", value.name = "PB")
    fish_pb_long[, method := gsub("^PB_", "", method)]
    fish_pb_long <- fish_pb_long[!is.na(PB)]
    fish_pb_long[, FG_label := factor(FG_label, levels = fish_fg_label_order)]
    method_label_map_dt <- read_validation_reference("pb_method_label_map.csv", required_cols = c("method", "label"))
    method_label_map <- setNames(method_label_map_dt$label, method_label_map_dt$method)
    fish_pb_long[, is_chosen := mapply(function(m, chosen) grepl(method_label_map[[m]], chosen, ignore.case = TRUE),
                                       method, PB_method)]
    p_pb_methods <- ggplot(fish_pb_long, aes(x = method, y = PB)) +
      geom_point(aes(color = is_chosen, size = is_chosen)) +
      scale_color_manual(values = c(`TRUE` = "firebrick", `FALSE` = "grey50"),
                         labels = c(`TRUE` = "Chosen for FG average", `FALSE` = "Other method"), name = NULL) +
      scale_size_manual(values = c(`TRUE` = 4, `FALSE` = 2.5), guide = "none") +
      facet_wrap(~ FG_label, scales = "free_y", labeller = ggplot2::label_wrap_gen(width = 28)) +
      wm_theme(base_size = 11) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "bottom") +
      labs(title = "P/B method comparison - fish, by functional group",
           subtitle = "Each point is one species x method; panels are FGs (not individual species)",
           x = NULL, y = expression(P/B~(year^-1)))
    ggsave(file.path(plot_dir, "fish_PB_methods_comparison_by_FG.png"), p_pb_methods, width = 14, height = 11, dpi = PLOT_DPI)
    
    qb_cols <- intersect(c("QB_PalomaresPauly_1998Z", "QB_PalomaresPauly_1998noZ", "QB_ChristensenPauly_1992", "QB_ChristensenEtAl_2008"), names(fish_results))
    fish_qb_long <- melt(fish_results[, c("Species", "FG_label", "QB_method", ..qb_cols)],
                         id.vars = c("Species", "FG_label", "QB_method"), variable.name = "method", value.name = "QB")
    fish_qb_long[, method := gsub("^QB_", "", method)]
    fish_qb_long <- fish_qb_long[!is.na(QB)]
    fish_qb_long[, FG_label := factor(FG_label, levels = fish_fg_label_order)]
    qb_label_map_dt <- read_validation_reference("qb_method_label_map.csv", required_cols = c("method", "label"))
    qb_label_map <- setNames(qb_label_map_dt$label, qb_label_map_dt$method)
    fish_qb_long[, is_chosen := mapply(function(m, chosen) grepl(qb_label_map[[m]], chosen, fixed = TRUE),
                                       method, QB_method)]
    p_qb_methods <- ggplot(fish_qb_long, aes(x = method, y = QB)) +
      geom_point(aes(color = is_chosen, size = is_chosen)) +
      scale_color_manual(values = c(`TRUE` = "firebrick", `FALSE` = "grey50"),
                         labels = c(`TRUE` = "Chosen for FG average", `FALSE` = "Other method"), name = NULL) +
      scale_size_manual(values = c(`TRUE` = 4, `FALSE` = 2.5), guide = "none") +
      facet_wrap(~ FG_label, scales = "free_y", labeller = ggplot2::label_wrap_gen(width = 28)) +
      wm_theme(base_size = 11) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "bottom") +
      labs(title = "Q/B method comparison - fish, by functional group",
           subtitle = "Each point is one species x method; panels are FGs (not individual species)",
           x = NULL, y = expression(Q/B~(year^-1)))
    ggsave(file.path(plot_dir, "fish_QB_methods_comparison_by_FG.png"), p_qb_methods, width = 14, height = 11, dpi = PLOT_DPI)
  }
  
  ## --- FG_PB_QB_comparison*.png - the final, chosen PB/QB-by-FG figure -
  ## --- (dot-whisker, spread across ALL methods/dispatch groups, not ----
  ## --- just fish). Paginated since height scales with FG count and -----
  ## --- ggsave has a 50in hard limit. -------------------------------------
  save_paginated_pb_qb_plot <- function(pb_mean, pb_long, qb_mean, qb_long, label_order,
                                        pb_x_lab, qb_x_lab, file_prefix, plot_dir,
                                        height_per_row = 0.35, width_in = 16, dpi = PLOT_DPI,
                                        max_height_in = 40) {
    n_per_page <- max(10, floor(max_height_in / height_per_row))
    pages <- if (length(label_order) <= n_per_page) list(label_order) else split(label_order, ceiling(seq_along(label_order) / n_per_page))
    saved <- character(0)
    for (i in seq_along(pages)) {
      page_labels <- pages[[i]]
      page_height <- max(6, height_per_row * length(page_labels))
      p_pb_i <- ggplot() +
        geom_segment(data = pb_mean[Label %in% page_labels], aes(x = Mean - SD, xend = Mean + SD, y = Label, yend = Label), linewidth = 0.7, colour = "black") +
        geom_point(data = pb_mean[Label %in% page_labels], aes(x = Mean, y = Label), shape = "|", size = 5, colour = "black") +
        geom_point(data = pb_long[Label %in% page_labels], aes(x = Value, y = Label, colour = method, fill = method), shape = 21, size = 2.5, alpha = 0.7) +
        scale_colour_brewer(palette = "Set1") + scale_fill_brewer(palette = "Set1") +
        wm_theme(base_size = 12) + theme(legend.position = "bottom", panel.grid.minor.y = element_blank()) +
        labs(x = pb_x_lab, y = NULL, colour = "Method", fill = "Method")
      p_qb_i <- ggplot() +
        geom_segment(data = qb_mean[Label %in% page_labels], aes(x = Mean - SD, xend = Mean + SD, y = Label, yend = Label), linewidth = 0.7, colour = "black") +
        geom_point(data = qb_mean[Label %in% page_labels], aes(x = Mean, y = Label), shape = "|", size = 5, colour = "black") +
        geom_point(data = qb_long[Label %in% page_labels], aes(x = Value, y = Label, colour = method, fill = method), shape = 21, size = 2.5, alpha = 0.7) +
        scale_colour_brewer(palette = "Set1") + scale_fill_brewer(palette = "Set1") +
        wm_theme(base_size = 12) + theme(legend.position = "bottom", panel.grid.minor.y = element_blank()) +
        labs(x = qb_x_lab, y = NULL, colour = "Method", fill = "Method")
      p_combined_i <- p_pb_i + p_qb_i
      fname <- if (length(pages) > 1) paste0(file_prefix, "_page", i, ".png") else paste0(file_prefix, ".png")
      fpath <- file.path(plot_dir, fname)
      ggsave(fpath, p_combined_i, width = width_in, height = page_height, dpi = dpi)
      saved <- c(saved, fpath)
    }
    message("[06_diagnostics.R plot] Saved: ", paste(basename(saved), collapse = ", "))
    invisible(saved)
  }
  
  exclude_cols <- c("PB", "QB", "PB_method", "QB_method")
  all_pb_method_cols <- setdiff(grep("^PB_", names(results_pb_qb), value = TRUE), c(exclude_cols, grep("_source$", names(results_pb_qb), value = TRUE)))
  all_qb_method_cols <- setdiff(grep("^QB_", names(results_pb_qb), value = TRUE), c(exclude_cols, grep("_source$", names(results_pb_qb), value = TRUE)))
  
  if (length(all_pb_method_cols) == 0 && length(all_qb_method_cols) == 0) {
    message("[06_diagnostics.R plot] FG_PB_QB_comparison skipped - no PB_*/QB_* method columns found in species_pb_qb_by_taxon_group.csv")
  } else {
    species_pb_long <- melt(results_pb_qb[, c("Species", "FG", "FG_name", "dispatch_group", "Biomass", ..all_pb_method_cols)],
                            id.vars = c("Species", "FG", "FG_name", "dispatch_group", "Biomass"), variable.name = "method", value.name = "PB")
    species_pb_long[, method := gsub("^PB_", "", method)]
    species_pb_long <- species_pb_long[!is.na(PB)]
    
    species_qb_long <- melt(results_pb_qb[, c("Species", "FG", "FG_name", "dispatch_group", "Biomass", ..all_qb_method_cols)],
                            id.vars = c("Species", "FG", "FG_name", "dispatch_group", "Biomass"), variable.name = "method", value.name = "QB")
    species_qb_long[, method := gsub("^QB_", "", method)]
    species_qb_long <- species_qb_long[!is.na(QB)]
    
    fg_pb_by_method <- species_pb_long[, .(PB = sum(Biomass * PB, na.rm = TRUE) / sum(Biomass[!is.na(PB)], na.rm = TRUE)), by = .(FG, FG_name, method)]
    fg_qb_by_method <- species_qb_long[, .(QB = sum(Biomass * QB, na.rm = TRUE) / sum(Biomass[!is.na(QB)], na.rm = TRUE)), by = .(FG, FG_name, method)]
    
    ## FG_name already comes straight from species_pb_qb_by_taxon_group.csv
    ## (03_pbqb-traits.R already resolved it there, including its own
    ## FG_WMed_2026.csv fallback) - no separate external-reference join
    ## needed here.
    fg_pb_by_method[, FG_num := as.character(as.integer(FG))]
    fg_qb_by_method[, FG_num := as.character(as.integer(FG))]
    fg_pb_by_method[, FG_label := fifelse(!is.na(FG_name), paste0(FG_num, "_", FG_name), as.character(FG_num))]
    fg_qb_by_method[, FG_label := fifelse(!is.na(FG_name), paste0(FG_num, "_", FG_name), as.character(FG_num))]
    
    fg_pb_mean <- fg_pb_by_method[, .(PB_mean = mean(PB, na.rm = TRUE), PB_sd = sd(PB, na.rm = TRUE)), by = .(FG_num, FG_label)]
    fg_qb_mean <- fg_qb_by_method[, .(QB_mean = mean(QB, na.rm = TRUE), QB_sd = sd(QB, na.rm = TRUE)), by = .(FG_num, FG_label)]
    
    ## sorted NUMERICALLY by FG number, descending so the lowest FG number
    ## sits at the TOP of the y-axis - same order shared by both PB and QB
    ## plots so an FG sits on the same row in both.
    fg_order_dt <- unique(rbindlist(list(fg_pb_mean[, .(FG_num, FG_label)], fg_qb_mean[, .(FG_num, FG_label)])))
    fg_order_dt[, FG_num := as.numeric(FG_num)]
    setorder(fg_order_dt, -FG_num)
    fg_label_order <- fg_order_dt$FG_label
    
    fg_pb_mean[, FG_label := factor(FG_label, levels = fg_label_order)]
    fg_pb_by_method[, FG_label := factor(FG_label, levels = fg_label_order)]
    fg_qb_mean[, FG_label := factor(FG_label, levels = fg_label_order)]
    fg_qb_by_method[, FG_label := factor(FG_label, levels = fg_label_order)]
    
    save_paginated_pb_qb_plot(
      pb_mean   = copy(fg_pb_mean)[, .(Label = FG_label, Mean = PB_mean, SD = PB_sd)],
      pb_long   = copy(fg_pb_by_method)[, .(Label = FG_label, Value = PB, method)],
      qb_mean   = copy(fg_qb_mean)[, .(Label = FG_label, Mean = QB_mean, SD = QB_sd)],
      qb_long   = copy(fg_qb_by_method)[, .(Label = FG_label, Value = QB, method)],
      label_order = fg_label_order,
      pb_x_lab  = expression(P/B~(year^-1)),
      qb_x_lab  = expression(Q/B~(year^-1)),
      file_prefix = "FG_PB_QB_comparison",
      plot_dir    = plot_dir
    )
  }
}

## --- embed the standalone validation PNGs generated just above (and by --
## --- 04_diets.R), so the compiled PDF really is "everything in one -----
## --- place" rather than just this script's own new checks. -------------
existing_pngs <- c(
  file.path(out_dir, "plots", "validation", "PQ_ratio_by_fg.png"),
  file.path(out_dir, "plots", "validation", "fg_pb_qb_scatter.png"),
  file.path(out_dir, "plots", "validation", "F_by_fg.png"),
  file.path(out_dir, "plots", "validation", "fish_PB_methods_comparison_by_FG.png"),
  file.path(out_dir, "plots", "validation", "fish_QB_methods_comparison_by_FG.png"),
  file.path(out_dir, "plots", "validation", "biomass_by_fg_source.png"),
  file.path(out_dir, "plots", "biomass", "survey_outlier_before_after.png"),   # 01: haul-outlier removal effect
  file.path(out_dir, "plots", "diets", "diet_matrix_heatmap.png")
)
embedded_png_pages <- list()
for (png_path in existing_pngs) {
  if (!file.exists(png_path)) next
  embedded_png_pages[[basename(png_path)]] <- tryCatch({
    img <- png::readPNG(png_path)
    ggplot() + annotation_raster(img, xmin = 0, xmax = 1, ymin = 0, ymax = 1) +
      xlim(0, 1) + ylim(0, 1) +
      labs(caption = paste0("(already produced by an earlier pipeline script: ", basename(png_path), ")")) +
      theme_void() + theme(plot.caption = element_text(size = 7, colour = "grey50"))
  }, error = function(e) { message("[06_diagnostics.R plot] could not embed ", png_path, " - ", conditionMessage(e)); NULL })
}

## FG_PB_QB_comparison_*.png - the final, chosen PB/QB-by-FG figure(s),
## one or more numbered pages depending on how many FGs there are,
## generated by save_paginated_pb_qb_plot() just above. Still globbed
## rather than a fixed filename, since the page count varies with FG count.
pb_qb_comparison_pngs <- sort(Sys.glob(file.path(out_dir, "plots", "validation", "FG_PB_QB_comparison*.png")))
for (png_path in pb_qb_comparison_pngs) {
  embedded_png_pages[[basename(png_path)]] <- tryCatch({
    img <- png::readPNG(png_path)
    ggplot() + annotation_raster(img, xmin = 0, xmax = 1, ymin = 0, ymax = 1) +
      xlim(0, 1) + ylim(0, 1) +
      labs(caption = paste0("(already produced by an earlier pipeline script: ", basename(png_path), ")")) +
      theme_void() + theme(plot.caption = element_text(size = 7, colour = "grey50"))
  }, error = function(e) { message("[06_diagnostics.R plot] could not embed ", png_path, " - ", conditionMessage(e)); NULL })
}
embedded_png_pages <- embedded_png_pages[!sapply(embedded_png_pages, is.null)]
if (length(embedded_png_pages) > 0) {
  message("[06_diagnostics.R] Embedding ", length(embedded_png_pages), " already-existing validation PNG(s) from",
          " earlier pipeline scripts into the compiled PDF too: ", paste(names(embedded_png_pages), collapse = ", "), ".")
}
validation_plots <- c(validation_plots, embedded_png_pages)

VALIDATION_PLOTS_PDF <- file.path(plot_dir, "validation_plots_ALL.pdf")
if (length(validation_plots) == 0) {
  message("\n[06_diagnostics.R] STEP C - no validation plot could be built (every source REVIEW csv was either",
          " missing or empty) - nothing written to ", VALIDATION_PLOTS_PDF, ".")
} else {
  pdf(VALIDATION_PLOTS_PDF, width = 11, height = 8)   # same open-loop-close PDF pattern 02_fisheries.R's own validation_plots list uses
  ## Larger text on each page, except the tall one-row-per-FG pages, which
  ## would not fit an 8-inch page at that size (their PNGs are 14 in tall).
  .tall <- c("01b_biomass_vs_old_model_by_fg", "01c_biomass_vs_old_model_as_published", "16_pedigree", "15d_all_models_B", "15d_all_models_PB", "15d_all_models_QB", "12c_F_by_fleet")
  .fin <- function(p) if (exists("wm_finish", mode = "function") && inherits(p, c("ggplot", "patchwork"))) tryCatch(wm_finish(p, 11, 8), error = function(e) { message("[figure_style] PDF page kept as drawn: ", conditionMessage(e)); p }) else p
  for (nm in names(validation_plots)) print(if (nm %in% .tall) validation_plots[[nm]] else .fin(validation_plots[[nm]]))
  dev.off()
  ## The per-FG biomass-vs-old-model plot has ~one row per FG
  ## (potentially 90+) - the shared 10x7in PNG size every other check uses
  ## would cram all those labels unreadably. Its OWN standalone PNG (not
  ## the PDF page, which stays a fixed page size like every other page)
  ## gets a height that scales with how many FGs it actually plotted, so
  ## the labels stay legible even if it's a tall image.
  n_fg_biomass_plot <- tryCatch(
    comparison_dt[metric == "Biomass" & !is.na(ratio) & is.finite(ratio) & ratio > 0, uniqueN(FG_name)],
    error = function(e) 0)
  .own_png <- c("01_old_vs_new_comparison", "01b_biomass_vs_old_model_by_fg", "01c_biomass_vs_old_model_as_published")
  unlink(file.path(plot_dir, paste0(.own_png, ".png")))   # remove the copies older runs wrote
  for (nm in names(validation_plots)) {
    ## embedded_png_pages' names are basename(png_path) - already-existing
    ## PNGs produced by an earlier pipeline script, keyed WITH their ".png"
    ## extension (so they can be embedded as PDF pages above). Re-saving
    ## one of those here via paste0(nm, ".png") was producing a duplicate
    ## file named "<name>.png.png" for no reason - the real PNG already
    ## exists at its own original path, so just skip it.
    if (nm %in% names(embedded_png_pages)) next
    ## these three already have their own PNG (saved above under a
    ## descriptive name); a second copy here was the same figure twice
    if (nm %in% .own_png) next
    ht <- if (nm %in% c("01b_biomass_vs_old_model_by_fg", "01c_biomass_vs_old_model_as_published", "16_pedigree", "15d_all_models_B", "15d_all_models_PB", "15d_all_models_QB", "12c_F_by_fleet")) 14 else if (nm == "15_prebal") 5 else 7
    p_save <- validation_plots[[nm]]; readable <- TRUE
    wd <- 10
    if (nm %in% c("15d_all_models_B", "15d_all_models_PB", "15d_all_models_QB")) {   # patchwork point plot + table: own sizes
      n_rows <- tryCatch(length(p_save[[1]]$scales$get_scales("y")$limits), error = function(e) 70L)
      ht <- max(6, 0.17 * n_rows + 2.2); wd <- 12; readable <- FALSE
    }
    if (nm %in% c("12e_F_vs_stock_assessment", "12f_F_ratio_vs_stock_assessment")) {   # height grows with the number of species
      n_sp <- tryCatch(if (nm == "12e_F_vs_stock_assessment") length(unique(p_save$data$lab)) else length(unique(p_save$data$species)), error = function(e) 12L)
      ht <- if (nm == "12e_F_vs_stock_assessment") 2.9 * ceiling(n_sp / 3) + 2 else 0.45 * n_sp + 2.5
      wd <- 12; readable <- FALSE
    }
    if (identical(nm, "12g_F_by_stock_own_gsas")) {   # one row per assessed stock
      n_st <- tryCatch(length(unique(p_save$data$lab)), error = function(e) 40L)
      ht <- max(6, 0.25 * n_st + 2.5); wd <- 12; readable <- FALSE
    }
    if (identical(nm, "13_ecosim_ts_assessment")) {
      ## height grows with the number of series so every y label fits at a
      ## readable size (the general minimum text size made 60+ labels overlap)
      n_series <- tryCatch(length(unique(p_save$data$series)), error = function(e) 60L)
      ht <- max(7, 0.16 * n_series + 2)
      p_save <- p_save + theme(axis.text.y = element_text(size = 8), axis.text.x = element_text(size = 9))
      readable <- FALSE
    }
    tryCatch(ggsave(file.path(plot_dir, paste0(nm, ".png")), p_save, width = wd, height = ht, dpi = PLOT_DPI, bg = "white",
                    limitsize = FALSE, readable = readable),
             error = function(e) NULL)
  }
  message("\n[06_diagnostics.R] STEP C - ", length(validation_plots), " page(s) written to '", VALIDATION_PLOTS_PDF,
          "' (one PDF, every check this script could build a plot for, plus the standalone validation PNGs already",
          " produced by 01-04_*.R) and as individual PNGs under '", plot_dir, "'. A check missing from this PDF",
          " either had nothing to flag (clean) or its source REVIEW csv doesn't exist yet - see the message above",
          " naming which one and why, and validation_summary_ALL.csv for the full checklist either way.")
}

message("\n[06_diagnostics.R] Done. Three files to look at first: ",
        "validation_plots_ALL.pdf (a compiled page per check - start here), ",
        "comparison_with_old_westmed_estimates_REVIEW.csv (old vs. new, by FG), and ",
        "validation_summary_ALL.csv (a plain-text index of every check, in one place).")

## --- Close run log --------------------------------------------------------
if (exists(".orig_message", envir = .GlobalEnv, inherits = FALSE)) {
  assign("message", .orig_message, envir = .GlobalEnv)  # undo the message() mirror
  rm(.orig_message, envir = .GlobalEnv)
}
sink()
close(.run_log_con)
options(error = NULL)   # do not leave the log handler in the R session
