## EwE-toolkit - start here. This file: start.R
## =================================================================
## Created by: Daniel Vilas
##
## In RStudio, with EwE-toolkit.Rproj open (or R in this folder):
##
##   source("start.R")
##
## The home page of the suite opens in your browser, with one card per
## tool: WMed-EwEbuilder (the input builder page), DietMiner and
## EwERunner and DiagnosEwE. "Open" starts a tool in the
## background and opens it in a new tab. Keep R open while you work.
## First time on a computer: source("WMed-EwEbuilder/install_packages.R"),
## or, for the exact versions of the reference computer,
## renv::restore(lockfile = "renv.lock", prompt = FALSE)
## =================================================================

local({
  root <- getwd()
  if (!file.exists(file.path(root, "shared", "home", "app.R"))) {
    f <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
    if (!is.null(f)) root <- dirname(normalizePath(f))
  }
  if (!file.exists(file.path(root, "shared", "home", "app.R")))
    stop("Run this from the EwE-toolkit folder (open EwE-toolkit.Rproj in RStudio), then source(\"start.R\").", call. = FALSE)
  need <- c("shiny", "bslib", "callr", "processx", "httpuv")
  miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss)) stop("Missing packages: ", paste(miss, collapse = ", "),
                         ". Install them once with source(\"WMed-EwEbuilder/install_packages.R\") and restart R.", call. = FALSE)
  ## installed versions against renv.lock (written by tools/lock_packages.R), when there is one
  lock <- file.path(root, "renv.lock")
  if (file.exists(lock) && requireNamespace("jsonlite", quietly = TRUE)) {
    pk <- jsonlite::read_json(lock)$Packages
    want <- vapply(pk, function(x) as.character(x$Version), "")
    have <- vapply(names(pk), function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_), "")
    diff <- names(pk)[is.na(have) | have != want]
    if (length(diff)) message(length(diff), " package(s) differ from renv.lock (", paste(utils::head(diff, 6), collapse = ", "),
                              if (length(diff) > 6) ", ...", "), so results may differ from the reference computer. ",
                              "To install the locked versions: renv::restore(lockfile = \"renv.lock\", prompt = FALSE)")
  }
  shiny::runApp(file.path(root, "shared", "home"), launch.browser = function(u) utils::browseURL(u))
})
