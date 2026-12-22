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
## EcospaceRunner (ValidEwE when it exists). "Open" starts a tool in the
## background and opens it in a new tab. Keep R open while you work.
## First time on a computer: source("WMed-EwEbuilder/install_packages.R")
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
  shiny::runApp(file.path(root, "shared", "home"), launch.browser = function(u) utils::browseURL(u))
})
