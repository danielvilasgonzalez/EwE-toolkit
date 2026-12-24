## EwE-toolkit - record the R package versions. This file: tools/lock_packages.R
## =================================================================
## Created by: Daniel Vilas
##
## Writes renv.lock in the repository folder: the exact version of every R
## package the toolkit uses (found by reading its scripts), so another
## computer, or this one in a year, can install the same versions.
##
## Run it on the reference computer when the pipeline works as wanted:
##   source("tools/lock_packages.R")
## then commit renv.lock. It does not change your library or turn the
## folder into an renv project (no .Rprofile, no private library).
##
## To install the locked versions on another computer:
##   renv::restore(lockfile = "renv.lock", prompt = FALSE)
## =================================================================

if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv")
root <- if (file.exists("start.R")) getwd() else stop("Run this from the EwE-toolkit folder (open EwE-toolkit.Rproj).")
folders <- intersect(c("WMed-EwEbuilder", "DietMiner", "EwERunner", "DiagnosEwE", "shared", "tests"), list.dirs(root, recursive = FALSE, full.names = FALSE))
deps <- renv::dependencies(c(file.path(root, folders), file.path(root, "start.R")), progress = FALSE, quiet = TRUE)
pkgs <- sort(setdiff(unique(deps$Package), c("R", rownames(utils::installed.packages(priority = "base")))))
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) message("Not installed here, so not locked: ", paste(missing, collapse = ", "))
renv::snapshot(project = root, lockfile = file.path(root, "renv.lock"), packages = setdiff(pkgs, missing), prompt = FALSE)
message("renv.lock written with ", length(setdiff(pkgs, missing)), " packages (R ", getRversion(), "). Commit it.")
