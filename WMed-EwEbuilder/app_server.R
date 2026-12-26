## WMed-EwEbuilder - building Ecopath with Ecosim inputs for the Western Mediterranean
## (biomass, fisheries, P/B, Q/B, traits and diets). This file: app_server.R
## =================================================================
## app_server.R
## Created by: Daniel Vilas
##
## The page's server code: runs for every visitor (input, output and session
## come from the page). Runs the pipeline, shows progress, results and checks.
## Kept in its own R file (not inside WMed-EwEbuilder.qmd) so it can be
## edited and tested like any script, and RStudio's Visual editor cannot
## rewrap or overwrite it. Sourced by the page with local = TRUE.
## =================================================================

## Paths: found by wmed_paths.R, the same way run_pipeline_demo.R finds them.
.git_dir <- normalizePath("..")   # this .qmd sits in <git_dir>/scripts
if (!exists("wm_theme", mode = "function")) source(file.path(.git_dir, "shared", "figure_style.R"), local = TRUE)   # shared figure style
## Every ggplot on this page goes through the shared style (wm_finish in
## shared/figure_style.R): the same text sizes, frame and colours as the saved
## figures, with titles at 14 pt on screen whatever the plot width.
renderPlot <- function(expr, ..., env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  f <- shiny::exprToFunction(expr, env, quoted = TRUE)
  shiny::renderPlot({
    p <- f()
    if (inherits(p, c("ggplot", "patchwork")) && exists("wm_finish", mode = "function")) tryCatch(wm_finish(p, 10, 7, base_pt = 14), error = function(e) p) else p
  }, ...)
}
source(file.path(.git_dir, "WMed-EwEbuilder", "wmed_paths.R"), local = TRUE)
.paths <- wmed_find_paths(.git_dir)  # config.local.R > config.R > standard pCloud Drive place
## Paths shown on the page: the real full path on this computer (e.g.
## /Users/<name>/WMed_EwE_output, C:/Users/<name>/Documents/...), so each
## user sees exactly where their folders are. Set
## options(wmed.short_paths = TRUE) to show the home folder as "~" instead
## (e.g. for a projector or a screenshot).
.show_path <- function(p) {
  if (is.null(p) || !length(p) || is.na(p)) return(p)
  p2 <- gsub("\\\\", "/", normalizePath(path.expand(p), winslash = "/", mustWork = FALSE))
  if (!isTRUE(getOption("wmed.short_paths", FALSE))) return(p2)
  h <- normalizePath(path.expand("~"), winslash = "/", mustWork = FALSE)
  if (startsWith(p2, h)) paste0("~", substring(p2, nchar(h) + 1)) else p2
}
.base_out <- unname(.paths$out_dir)   # main output folder: default-input results, caches, the page's run files
## Results shown on the page: the folder of one run (wmed_paths.R:
## wmed_run_name). Default inputs -> .base_out; any other area, years or FG
## table -> .base_out/runs/<name>. Picked in the Results card, and set to
## the run's folder when a run from this page finishes. .out_dir, .plot_dir,
## .wb_path and .diet_path follow it (active bindings).
.results_dir <- reactiveVal(.base_out)
makeActiveBinding(".out_dir", function() shiny::isolate(.results_dir()), environment())
## Run files live in out_dir/.qmd_run (not in R's temporary folder), so a page
## reopened later still knows the last run started from here, and a run
## that is still going.
.run_dir <- if (!is.na(.base_out) && dir.exists(.base_out)) file.path(.base_out, ".qmd_run") else file.path(tempdir(), "wmed_qmd_run")
dir.create(.run_dir, showWarnings = FALSE, recursive = TRUE)
.status_file <- file.path(.run_dir, "status.txt")       # "done" or "error: ..." when the run ends; its time = end
.console <- file.path(.run_dir, "console.txt")          # everything the run prints
.progress_file <- file.path(.run_dir, "progress.txt")   # "--- Step i/7 ..." lines
.pid_file <- file.path(.run_dir, "pid.txt")             # process id of the run
.settings_file <- file.path(.run_dir, "settings.R")     # settings block of the run; its time = start

## Whole-GSA area of each GSA from the map polygons (km2). An approximate
## preview only: 01 computes the real A_model from the GSA shapefile and
## the bathymetry (795,431 km2 for GSAs 1-11 in the 2026-10-15 run, before GSA 12 was added; the
## simplified polygons give about 1 % more).
.gsa_km2 <- tryCatch({
  g <- sf::st_read(file.path(.git_dir, "WMed-EwEbuilder", "gsa_boundaries_westmed.geojson"), quiet = TRUE)
  a <- tapply(as.numeric(sf::st_area(g)) / 1e6, g$gsa_num, sum)
  setNames(as.numeric(a), names(a))
}, error = function(e) NULL)
## Depth cells of the model area written by 01 (out_dir/biomass/
## model_area_cells.csv: GSA x depth band, km2, from the NOAA bathymetry).
## With whole_gsa it holds every depth band, so both bases can be summed
## from it: 10-800 m = cells with Depth_min_m >= 10 and Depth_max_m <= 800.
model_cells <- reactive({
  last_finished()
  f <- if (!is.na(.out_dir)) file.path(.out_dir, "biomass", "model_area_cells.csv") else ""
  if (!file.exists(f)) return(NULL)
  x <- tryCatch(as.data.frame(fread(f)), error = function(e) NULL)
  if (is.null(x) || !all(c("AreaID", "Depth_min_m", "Depth_max_m", "area_km2") %in% names(x))) NULL else x
})
## --- Other apps of the suite: started in the background, opened in a new tab ---
## Each app (<name>) runs in its own R process (callr) on a free local
## port, started once per R session and reused; it stops when this R
## session ends. A link is also shown, for browsers that block the new tab.
.suite_apps <- c(suite_diet = "DietMiner", suite_runner = "EwERunner", suite_diag = "DiagnosEwE")
.suite_run <- new.env()
.suite_up <- function(port) isTRUE(suppressWarnings(tryCatch({ con <- url(sprintf("http://127.0.0.1:%d", port)); open(con); close(con); TRUE },
                                                             error = function(e) FALSE)))
.suite_open <- function(app) {
  dir <- file.path(.git_dir, app)
  if (!dir.exists(dir)) return(showNotification(paste0(app, " is not in this copy of the repository (", app, " folder): pull the latest code."), type = "error"))
  if (!requireNamespace("callr", quietly = TRUE)) return(showNotification("Install the R package callr to start the other apps from here (install.packages('callr')), or run shiny::runApp('" %+% app %+% "').", type = "error", duration = 15))
  r <- .suite_run[[app]]
  if (is.null(r) || !r$proc$is_alive()) {
    port <- httpuv::randomPort()
    log <- file.path(tempdir(), paste0(app, "_log.txt"))
    proc <- callr::r_bg(function(dir, port) shiny::runApp(dir, port = port, host = "127.0.0.1", launch.browser = FALSE),
                        args = list(dir = dir, port = port), stdout = log, stderr = "2>&1", supervise = TRUE)
    r <- list(proc = proc, port = port, log = log); assign(app, r, envir = .suite_run)
    ok <- FALSE
    withProgress(message = paste("Starting", app), value = 0.2, {
      for (i in 1:60) { Sys.sleep(0.5); incProgress(0.012); if (.suite_up(port)) { ok <- TRUE; break }; if (!proc$is_alive()) break }
    })
    if (!ok) {
      msg <- tryCatch(paste(utils::tail(readLines(log, warn = FALSE), 6), collapse = "\n"), error = function(e) "")
      return(showNotification(tags$div(paste(app, "did not start."), tags$pre(style = "white-space:pre-wrap;font-size:11px", msg)), type = "error", duration = 20))
    }
  }
  u <- sprintf("http://127.0.0.1:%d", r$port)
  session$sendCustomMessage("wm_open_url", u)
  suite_tick(suite_tick() + 1)
}
`%+%` <- function(a, b) paste0(a, b)
suite_tick <- reactiveVal(0)
for (.id in names(.suite_apps)) local({ id <- .id; observeEvent(input[[id]], .suite_open(.suite_apps[[id]]), ignoreInit = TRUE) })
output$suite_links <- renderUI({ suite_tick()
  l <- lapply(unname(.suite_apps), function(a) { r <- .suite_run[[a]]; if (is.null(r) || !r$proc$is_alive()) return(NULL)
    tags$a(href = sprintf("http://127.0.0.1:%d", r$port), target = "_blank", class = "small ms-1", paste0(a, " running \u2197")) })
  tagList(Filter(Negate(is.null), l)) })

## --- Functional groups: the species -> FG csv the run uses -------------------
.pcloud_dir <- .paths$pcloud_dir
.fg_default <- if (!is.na(.pcloud_dir)) file.path(.pcloud_dir, "data", "FG_WMed_2026.csv") else NA_character_
.fg_choices <- if (!is.na(.pcloud_dir) && dir.exists(file.path(.pcloud_dir, "data")))
  list.files(file.path(.pcloud_dir, "data"), "^FG.*\\.csv$", full.names = TRUE, ignore.case = TRUE) else character(0)
updateSelectInput(session, "fg_file", choices = setNames(.fg_choices, basename(.fg_choices)),
                  selected = if (.fg_default %in% .fg_choices) .fg_default else .fg_choices[1])
fg_path <- reactiveVal(.fg_default)
run_target <- reactiveVal(NULL)   # output folder of the run started from this page
## Output folder of a run with the inputs set on the page now (same rule as run_pipeline_demo.R)
.inputs_run_dir <- function() {
  custom <- identical(input$area_mode, "custom")
  yr <- function(v) if (length(v) == 2) seq(v[1], v[2]) else v
  wmed_run_dir(.base_out, wmed_run_name(
    area_mode = if (custom) "custom" else "westmed", gsas = if (custom) integer(0) else as.integer(input$gsas),
    basis = if (is.null(input$basis)) "whole_gsa" else input$basis, area_name = input$area_name,
    year_ecopath = yr(input$ecopath_years), ts_years = yr(input$ts_years),
    fg_file = { f <- fg_path(); if (is.null(f) || is.na(f)) NULL else f },
    own_survey = length(survey_files()) > 0 || !is.na(other_survey())))
}
.run_label <- function(d) {
  if (is.null(d) || is.na(d)) return("-")
  ## the full path on this computer, so the user can open the folder
  if (identical(normalizePath(d, mustWork = FALSE), normalizePath(.base_out, mustWork = FALSE)))
    paste0(.show_path(d), " (main output folder, default inputs)") else .show_path(d)
}
observeEvent(input$fg_file, if (nzchar(input$fg_file)) fg_path(input$fg_file))
catch_path <- reactiveVal(NA_character_)
observeEvent(input$catch_upload, {   # an uploaded catchability table is kept next to the run files
  dest <- file.path(.run_dir, paste0("catchability_", gsub("[^A-Za-z0-9_.-]", "_", input$catch_upload$name)))
  file.copy(input$catch_upload$datapath, dest, overwrite = TRUE)
  x <- tryCatch(fread(file = dest), error = function(e) NULL)
  if (is.null(x) || !all(c("ScientificName", "q") %in% names(x))) {
    showNotification("The catchability table needs columns ScientificName and q.", type = "error"); return() }
  catch_path(normalizePath(dest))
  showNotification(sprintf("Catchability table loaded: %d species.", nrow(x)), duration = 5)
})
## --- Survey biomass upload (card 4) -------------------------------------
## Biomass from any survey: species, year, biomass_t_km2 (OTHER_SURVEY_FILE).
## Kept in <run files>/survey_upload/. Own MEDITS/MEDIAS files can still be
## set in a settings file (MEDITS_TA_FILE, MEDITS_TB_FILE, MEDITS_TC_FILE,
## MEDIAS_DIR), not on the page.
survey_files <- reactiveVal(list())
.survey_dir <- file.path(.run_dir, "survey_upload")
## --- Ecospace base map (depth .asc) for 05b ------------------------------
ecospace_depth <- reactiveVal(NA_character_)
observeEvent(input$ecospace_depth_upload, {
  up <- input$ecospace_depth_upload
  d <- file.path(.run_dir, "ecospace_basemap"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  asc <- up[grepl("\\.asc$", up$name, ignore.case = TRUE), ]
  if (!nrow(asc)) { showNotification("Upload the depth map as an ESRI ASCII grid (.asc), optionally with its .prj.", type = "error"); return() }
  for (i in seq_len(nrow(up))) file.copy(up$datapath[i], file.path(d, up$name[i]), overwrite = TRUE)
  f <- normalizePath(file.path(d, asc$name[1]))
  g <- tryCatch(terra::rast(f), error = function(e) NULL)
  if (is.null(g)) { showNotification("Could not read the .asc file.", type = "error"); return() }
  ecospace_depth(f)
  showNotification(sprintf("Ecospace base map: %d x %d cells of %.4g, %d water cells (depth > 0).", terra::ncol(g), terra::nrow(g),
                           terra::res(g)[1], sum(abs(terra::values(g, mat = FALSE)) > 0, na.rm = TRUE)), duration = 8)
})
output$esp_cell_km <- renderText({
  a <- input$esp_cell_arcmin; if (is.null(a) || !is.finite(a)) return("")
  sprintf("= %.4g degrees, about %.1f km E-W x %.1f km N-S at 40\u00b0N", a / 60, a / 60 * 111.32 * cos(40 * pi / 180), a / 60 * 111.32)
})
## common grids of the repo (grids/grid_registry.csv, 05g)
.esp_grid_reg <- tryCatch(data.table::fread(file.path(.git_dir, "grids", "grid_registry.csv"), sep = ";", dec = ","), error = function(e) NULL)
observe({
  r <- .esp_grid_reg
  if (is.null(r) || !nrow(r)) { updateSelectInput(session, "esp_common_grid", choices = c("(no grids - run WMed-EwEbuilder/05g_common_grids.R)" = "")); return() }
  ch <- split(setNames(r$id, sprintf("%s - %s' (%d x %d, %s water cells)", r$region, format(r$arcmin), r$ncols, r$nrows,
                                      format(r$water_cells, big.mark = ","))), r$label)
  updateSelectInput(session, "esp_common_grid", choices = ch, selected = if ("wmed_10arcmin" %in% r$id) "wmed_10arcmin" else r$id[1])
})
output$esp_common_info <- renderText({
  r <- .esp_grid_reg; id <- input$esp_common_grid
  if (is.null(r) || is.null(id) || !nzchar(id)) return("")
  x <- r[r$id == id]; if (!nrow(x)) return("")
  sprintf("%.4g\u00b0 cells, about %.1f x %.1f km; corner %.4g E, %.4g N; %s km\u00b2 of water", x$cellsize_deg, x$cell_km_ew, x$cell_km_ns,
          x$xllcorner, x$yllcorner, format(x$water_km2, big.mark = ","))
})
.esp_map_name <- function() {
  if (identical(input$esp_grid_mode, "common") && !is.null(input$esp_common_grid) && nzchar(input$esp_common_grid)) return(input$esp_common_grid)
  if (identical(input$esp_grid_mode, "file")) { f <- ecospace_depth(); if (is.na(f)) f <- "depth_wmed.asc"
    gsub("[^A-Za-z0-9_-]", "_", sub("\\.asc$", "", basename(f), ignore.case = TRUE)) }
  else paste0("grid_", gsub("\\.", "p", format(signif(as.numeric(input$esp_cell_arcmin), 4))), "arcmin")
}
output$esp_out_where <- renderUI({
  d <- file.path(.inputs_run_dir(), "environment", "ecospace_drivers", .esp_map_name())
  tags$div(class = "wm-help mt-2", "Written to ", tags$code(.show_path(d)), ": ", tags$code("historical/"), " and one folder per climate scenario (",
           tags$code("ssp126/"), ", ...), each with one folder per driver (", tags$code("sst, sbt, sss, pp, phyc"), "; files ", tags$code("sst_YYYY_MM.asc"),
           "), ", tags$code("depth_used.asc"), " (the Ecospace depth map), ", tags$code("ecospace_driver_index.csv"), " and a check figure.",
           if (dir.exists(d)) tags$span(" Last made ", format(file.mtime(d), "%d %b %Y %H:%M"), ".") else " Not made yet.")
})
## --- Ecospace map viewer: the .asc files of 05b, one month at a time ------
## colour-bar ticks: the bar's own min and max plus round values inside
.esp_bar_ticks <- function(rng, n = 4) {
  p <- pretty(rng, n); p <- p[p > rng[1] + 0.06 * diff(rng) & p < rng[2] - 0.06 * diff(rng)]
  sort(c(rng[1], p, rng[2]))
}
.esp_bar_axis <- function(rng, cex = 0.85) {
  at <- .esp_bar_ticks(rng)
  axis(1, at = at, labels = formatC(signif(at, 3), format = "fg", digits = 3), cex.axis = cex, mgp = c(3, 0.4, 0), tcl = -0.25)
  box(col = "black", lwd = 0.8)   # black frame around the colour bar
}
.esp_root <- function() file.path(.inputs_run_dir(), "environment", "ecospace_drivers")
.esp_maps <- reactive({
  run_state(); input$esp_grid_mode
  d <- .esp_root(); if (!dir.exists(d)) return(character(0))
  m <- list.dirs(d, full.names = FALSE, recursive = FALSE)
  m[file.exists(file.path(d, m, "historical", "ecospace_driver_index.csv")) | file.exists(file.path(d, m, "ecospace_driver_index.csv"))]
})
observe({
  m <- .esp_maps(); cur <- isolate(input$esp_view_map)
  updateSelectInput(session, "esp_view_map", choices = if (length(m)) m else c("(no maps yet - run 05b)" = ""),
                    selected = if (!is.null(cur) && cur %in% m) cur else if (length(m)) m[1] else "")
})
## folder of a base map's maps: the hindcast, or a climate scenario (05s -> 05b)
## layout of 05b: <base map>/historical/ and <base map>/<scenario>/ (older
## runs: the hindcast in <base map>/ itself, scenarios in <base map>/scenarios/)
.esp_scen_dir <- function(m, sc) {
  r <- file.path(.esp_root(), m)
  if (is.null(sc) || !nzchar(sc) || sc %in% c("historical", "hindcast"))
    return(if (dir.exists(file.path(r, "historical"))) file.path(r, "historical") else r)
  if (dir.exists(file.path(r, sc))) file.path(r, sc) else file.path(r, "scenarios", sc)
}
.esp_scen_label <- c(historical = "Historical (Copernicus)", hindcast = "Historical (Copernicus)",
                     ssp126 = "SSP1-2.6", ssp245 = "SSP2-4.5", ssp370 = "SSP3-7.0", ssp585 = "SSP5-8.5")
.esp_scens <- function(m) {
  if (is.null(m) || !nzchar(m)) return("historical")
  r <- file.path(.esp_root(), m)
  d <- c(list.dirs(r, recursive = FALSE, full.names = TRUE), list.dirs(file.path(r, "scenarios"), recursive = FALSE, full.names = TRUE))
  d <- d[file.exists(file.path(d, "ecospace_driver_index.csv")) & !basename(d) %in% c("historical", "scenarios")]
  c("historical", unique(basename(d)))
}
.esp_scen_choices <- function(m) { s <- .esp_scens(m); setNames(s, ifelse(is.na(.esp_scen_label[s]), s, .esp_scen_label[s])) }
observe({
  run_state(); m <- input$esp_view_map; ch <- .esp_scen_choices(m); cur <- isolate(input$esp_view_scen)
  updateSelectInput(session, "esp_view_scen", choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else "historical")
})
.esp_index <- reactive({
  m <- input$esp_view_map; req(m, nzchar(m))
  f <- file.path(.esp_scen_dir(m, input$esp_view_scen), "ecospace_driver_index.csv"); req(file.exists(f))
  fread(f)
})
## Variables: environmental drivers (spatio-temporal, per month) and
## habitat drivers (static: depth and the EUSeaMap habitat layers of 05b)
.esp_lab <- c(temp_surf = "SST - sea surface temperature", temp_bot = "SBT - sea bottom temperature", sal_surf = "SSS - sea surface salinity",
              npp = "PP - net primary production", phyto_c = "Phytoplankton carbon", phyto_large = "Large phytoplankton carbon",
              phyto_small = "Small phytoplankton carbon")
## variables of the two "all" views
.esp_group <- list(all_phys = c("temp_surf", "temp_bot", "sal_surf"), all_prod = c("npp", "phyto_c", "phyto_large", "phyto_small"))
.esp_group_title <- c(all_phys = "Physical drivers", all_prod = "Primary production drivers")
.esp_is_all <- function(v) !is.null(v) && v %in% names(.esp_group)
.esp_vars_of <- function(ix, v) intersect(.esp_group[[v]], unique(ix$variable))
.esp_hab_lab <- c(depth = "Depth", seagrass = "Seagrass (Posidonia, Cymodocea)", coralligenous = "Coralligenous", rock = "Rock",
                  biogenic = "Other biogenic", gravel = "Gravel (coarse sediment)", mixed = "Mixed sediment", sand = "Sand", mud = "Mud")
.esp_hab <- reactive({
  run_state(); m <- input$esp_view_map; req(m, nzchar(m))
  f <- file.path(.esp_root(), m, "habitat", "habitat_index.csv")
  if (file.exists(f)) tryCatch(fread(f), error = function(e) NULL) else NULL
})
observe({
  ix <- .esp_index(); env <- unique(ix$variable); hab <- .esp_hab(); cur <- isolate(input$esp_view_var)
  hl <- if (!is.null(hab) && nrow(hab)) hab$layer else "depth"
  ## two "all" views, so each holds fewer, larger maps
  grp <- c(if (any(env %in% .esp_group$all_phys)) c("All physical drivers (SST, SBT, SSS)" = "all_phys"),
           if (any(env %in% .esp_group$all_prod)) c("All primary production drivers (PP, phytoplankton)" = "all_prod"))
  env_ch <- c(grp, setNames(env, ifelse(is.na(.esp_lab[env]), env, .esp_lab[env])))
  hab_ch <- setNames(ifelse(hl == "depth", "depth", paste0("hab:", hl)), ifelse(is.na(.esp_hab_lab[hl]), hl, .esp_hab_lab[hl]))
  if (length(hl) > 1) hab_ch <- c("All habitat drivers" = "hab_all", hab_ch)
  ch <- list("Environmental drivers (spatio-temporal)" = as.list(env_ch), "Habitat drivers (static)" = as.list(hab_ch))   # as.list: a one-item group stays a group
  updateSelectInput(session, "esp_view_var", choices = ch, selected = if (!is.null(cur) && cur %in% c(env_ch, hab_ch)) cur else unname(env_ch[1]))
})
output$esp_view_slider <- renderUI({
  ix <- .esp_index(); v <- input$esp_view_var; req(v)
  if (v %in% c("depth", "hab_all") || startsWith(v, "hab:")) return(NULL)
  iv <- if (.esp_is_all(v)) ix[variable == .esp_vars_of(ix, v)[1]] else ix[variable == v]; req(nrow(iv) > 0)
  if (identical(input$esp_view_mode, "year")) {
    yrs <- sort(unique(iv$year))
    sliderInput("esp_view_year", NULL, min = min(yrs), max = max(yrs), value = min(yrs), step = 1, sep = "", width = "100%",
                animate = animationOptions(interval = 1500, loop = TRUE), ticks = TRUE)
  } else {
    ## a date slider: one step = one month on average (30.44 days), labelled "Jan 1995"; .esp_k() picks the month
    iv <- iv[order(time_step)]
    d <- as.Date(sprintf("%d-%02d-15", iv$year, ifelse(is.na(iv$month), 7L, iv$month)))
    tags$div(class = "wm-esp-month",
             sliderInput("esp_view_step", NULL, min = d[1], max = d[length(d)], value = d[1], step = 365.25 / 12, width = "100%",
                         timeFormat = "%b %Y", animate = animationOptions(interval = 700, loop = TRUE), ticks = TRUE))
  }
})
## row of the index picked by the month slider (nearest month to its date)
.esp_k <- function(iv) {
  t <- input$esp_view_step; if (is.null(t) || !nrow(iv)) return(1L)
  t <- as.Date(t); tt <- as.Date(sprintf("%d-%02d-15", iv$year, ifelse(is.na(iv$month), 7L, iv$month)))
  which.min(abs(as.numeric(tt - t)))
}
## the year or month shown, written out
output$esp_view_when <- renderUI({
  ix <- .esp_index(); v <- input$esp_view_var; req(v)
  if (v %in% c("depth", "hab_all") || startsWith(v, "hab:")) return(NULL)
  iv <- if (.esp_is_all(v)) ix[variable == .esp_vars_of(ix, v)[1]] else ix[variable == v]; req(nrow(iv) > 0)
  iv <- iv[order(time_step)]
  txt <- if (identical(input$esp_view_mode, "year")) {
    y <- input$esp_view_year; if (is.null(y)) y <- min(iv$year)
    sprintf("%s  (%d\u2013%d)", y, min(iv$year), max(iv$year))
  } else {
    k <- .esp_k(iv)
    sprintf("%s  (%s \u2013 %s)", .esp_when(iv$year[k], iv$month[k]), .esp_when(iv$year[1], iv$month[1]), .esp_when(iv$year[nrow(iv)], iv$month[nrow(iv)]))
  }
  tags$div(class = "wm-esp-when", txt)
})
output$esp_view_plot_ui <- renderUI({
  v <- input$esp_view_var; yr <- identical(input$esp_view_mode, "year")
  st <- identical(v, "depth") || identical(v, "hab_all") || startsWith(v, "hab:")
  plotOutput("esp_view_plot", height = "auto")                       # height follows the width (.esp_hratio)
})
## height / width of each view, so the maps fill the width whatever the window size
.esp_hratio <- function() {
  v <- input$esp_view_var; yr <- identical(input$esp_view_mode, "year"); if (is.null(v)) return(0.6)
  if (.esp_is_all(v)) { n <- length(.esp_vars_of(.esp_index(), v)); return(if (yr) 0.31 * n + 0.05 else (if (n > 2) 0.78 else 0.42)) }
  if (identical(v, "hab_all")) return(0.98)
  if (identical(v, "depth") || startsWith(v, "hab:")) return(0.62)
  if (yr) 0.72 else 0.78
}
.esp_raster <- function(f) { r <- terra::rast(f); terra::NAflag(r) <- -9999; r }
## Climatology of a variable and month (mean over all years of that month),
## cached; used by the "difference from the average year" view.
.esp_clim_memo <- new.env()
.esp_clim <- function(base, ix, vv, mo) {
  key <- paste(base, vv, mo, sep = "|")
  if (!is.null(.esp_clim_memo[[key]])) return(.esp_clim_memo[[key]])
  f <- ix[variable == vv & (if (is.na(mo)) is.na(month) else month == mo), file]
  cl <- terra::app(terra::rast(lapply(file.path(base, f), .esp_raster)), mean, na.rm = TRUE)
  assign(key, cl, envir = .esp_clim_memo); cl
}
## one map: the value, or its difference from the average year
.esp_get <- function(base, ix, row, anom) {
  r <- .esp_raster(file.path(base, row$file))
  if (isTRUE(anom)) r - .esp_clim(base, ix, row$variable, row$month) else r
}
.esp_pal <- function(v, anom = FALSE) {
  if (isTRUE(anom)) return(grDevices::hcl.colors(101, "Blue-Red 3"))
  if (grepl("^temp", v)) grDevices::hcl.colors(100, "RdYlBu", rev = TRUE) else if (v == "sal_surf") grDevices::hcl.colors(100, "Viridis") else
    grDevices::hcl.colors(100, "YlGn", rev = TRUE)
}
.esp_sym <- function(rs) { m <- max(abs(unlist(lapply(rs, function(r) terra::global(r, "range", na.rm = TRUE)))), na.rm = TRUE); if (!is.finite(m) || m == 0) m <- 1; c(-m, m) }
.esp_ulab <- function(u, anom) if (isTRUE(anom)) paste0("difference from the mean year, ", u) else u

## --- Drawing (ggplot2 + patchwork; also used for the PNG download) ---------
.esp_scol <- c(historical = "grey25", ssp119 = "#00ADCF", ssp126 = "#173C66", ssp245 = "#F79420", ssp370 = "#E71D25", ssp585 = "#951B1E")  # IPCC AR6 scenario colours
.esp_hab_short <- c(seagrass = "Seagrass", coralligenous = "Coralligenous", rock = "Rock", biogenic = "Other biogenic", gravel = "Gravel",
                    mixed = "Mixed sediment", sand = "Sand", mud = "Mud")
.esp_hab_col <- c(seagrass = "#2E8B57", coralligenous = "#E07A5F", rock = "#6D6875", biogenic = "#B5838D", gravel = "#C9A66B",
                  mixed = "#A3B18A", sand = "#F2D492", mud = "#7F5539")
.esp_land_memo <- new.env()
.esp_land <- function(crs) {
  key <- as.character(crs)
  if (!is.null(.esp_land_memo[[key]])) return(.esp_land_memo[[key]])
  f <- file.path(.git_dir, "WMed-EwEbuilder", "land_westmed.geojson")
  g <- if (file.exists(f)) tryCatch(sf::st_transform(sf::st_read(f, quiet = TRUE), sf::st_crs(crs)), error = function(e) NULL) else NULL
  assign(key, g, envir = .esp_land_memo); g
}
.esp_theme <- function(base = 12) {
  wm_theme(base_size = base) +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = "#EEF3F7", colour = NA),
                   panel.grid = ggplot2::element_line(colour = "white", linewidth = 0.3),
                   panel.border = ggplot2::element_rect(colour = "grey60", fill = NA, linewidth = 0.4),
                   axis.text = ggplot2::element_text(size = base * 0.7, colour = "grey35"), axis.title = ggplot2::element_blank(),
                   strip.text = ggplot2::element_text(face = "bold", size = base * 0.85, hjust = 0),
                   plot.title = ggplot2::element_text(face = "bold", size = base * 1.1), plot.subtitle = ggplot2::element_text(colour = "grey35", size = base * 0.85),
                   plot.caption = ggplot2::element_text(colour = "grey40", size = base * 0.75, hjust = 0),
                   legend.position = "bottom", legend.title = ggplot2::element_text(size = base * 0.8))
}
.esp_df <- function(r, nm = "value") { d <- terra::as.data.frame(r, xy = TRUE, na.rm = TRUE); names(d)[3] <- nm; d$x <- round(d$x, 6); d$y <- round(d$y, 6); d }
## colour bar of a given length (cm): ggplot2 >= 3.5 sizes guides through their theme, older versions through barwidth
.esp_cbar <- function(len = 10, thick = 0.32) {
  if (utils::packageVersion("ggplot2") >= "3.5.0")
    ggplot2::guide_colourbar(title.position = "top", nbin = 100,
                             theme = ggplot2::theme(legend.key.width = grid::unit(len, "cm"), legend.key.height = grid::unit(thick, "cm"),
                                                    legend.title = ggplot2::element_text(hjust = 0.5), legend.frame = ggplot2::element_rect(colour = "grey30"),
                                                    legend.ticks = ggplot2::element_line(colour = "grey30")))
  else ggplot2::guide_colourbar(title.position = "top", title.hjust = 0.5, frame.colour = "grey30", ticks.colour = "grey30", nbin = 100,
                                barwidth = grid::unit(len, "cm"), barheight = grid::unit(thick, "cm"))
}
.esp_fill <- function(v, anom = FALSE, lim = NULL, name = NULL, trans = "identity", breaks = ggplot2::waiver(), bar = 10) {
  pal <- if (isTRUE(anom)) grDevices::hcl.colors(101, "Blue-Red 3") else if (grepl("^temp", v)) rev(grDevices::hcl.colors(100, "RdYlBu")) else
    if (v == "sal_surf") grDevices::hcl.colors(100, "Mako") else if (v == "depth") rev(grDevices::hcl.colors(100, "Blues 3")) else
    if (v == "hab") rev(grDevices::hcl.colors(100, "YlOrBr")) else rev(grDevices::hcl.colors(100, "YlGn"))
  ggplot2::scale_fill_gradientn(colours = pal, limits = lim, oob = scales::squish, name = name, trans = trans, breaks = breaks,
                                guide = .esp_cbar(bar))
}
## base map: raster cells + coastline, the map's own extent and projection
.esp_gg <- function(d, dep, fill, facet = NULL, ncol = NULL, base = 12, strip_left = FALSE) {
  cr <- terra::crs(dep); e <- as.vector(terra::ext(dep)); land <- .esp_land(cr)
  ## geom_tile, not geom_raster: geom_raster does not work with coord_sf and
  ## fell back to tiles anyway, with a message on every redraw
  p <- ggplot2::ggplot(d) + ggplot2::geom_tile(ggplot2::aes(x, y, fill = value)) + fill
  if (!is.null(land)) p <- p + ggplot2::geom_sf(data = land, fill = "grey88", colour = "grey55", linewidth = 0.2, inherit.aes = FALSE)
  p <- p + ggplot2::coord_sf(crs = sf::st_crs(cr), default_crs = sf::st_crs(cr), xlim = e[1:2], ylim = e[3:4], expand = FALSE) + .esp_theme(base)
  if (!is.null(facet)) p <- p + ggplot2::facet_wrap(facet, ncol = ncol, strip.position = if (strip_left) "left" else "top")
  p
}
## robust colour limits (1st-99th percentile of the cell values, so a few extreme coastal
## cells do not flatten the map): over a sample of all the maps ("same for all years",
## cached) or over the maps shown
.esp_qlim_memo <- new.env()
.esp_q <- function(rs) { z <- unlist(lapply(rs, function(r) terra::values(r, mat = FALSE)), use.names = FALSE); z <- z[is.finite(z)]
  if (!length(z)) return(c(0, 1)); q <- stats::quantile(z, c(0.01, 0.99), names = FALSE); if (q[1] == q[2]) q + c(-1, 1) * max(abs(q[1]) * 0.01, 1e-6) else q }
.esp_qlim_all <- function(base, ix, vv) {
  key <- paste(base, vv, sep = "|"); if (!is.null(.esp_qlim_memo[[key]])) return(.esp_qlim_memo[[key]])
  iv <- ix[variable == vv]; k <- unique(round(seq(1, nrow(iv), length.out = min(36, nrow(iv)))))
  q <- .esp_q(lapply(file.path(base, iv$file[k]), .esp_raster)); assign(key, q, envir = .esp_qlim_memo); q
}
.esp_vlab <- function(v) if (v %in% names(.esp_lab)) sub(" - .*$", "", .esp_lab[[v]]) else v
.pr <- function(p) suppressMessages(suppressWarnings(print(p)))   # tiny float spacing differences of the grid
.esp_when <- function(y, mo) if (is.na(mo)) as.character(y) else paste(month.abb[mo], y)

## map mean through time: historical and every scenario of this base map
.esp_series_plot <- function(m, v, mark = NULL, base = 12) {
  .tt <- function(z) if (all(is.na(z$month))) z$year + 0.5 else z$year + (z$month - 0.5) / 12
  ser <- data.table::rbindlist(lapply(.esp_scens(m), function(sc) {
    f <- file.path(.esp_scen_dir(m, sc), "ecospace_driver_index.csv")
    z <- if (file.exists(f)) tryCatch(fread(f)[variable == v][order(time_step)], error = function(e) NULL) else NULL
    if (is.null(z) || !nrow(z)) NULL else data.table::data.table(scenario = sc, t = .tt(z), year = z$year, value = as.numeric(gsub(",", ".", z$mean)))
  }))
  if (!nrow(ser)) return(NULL)
  ann <- ser[, .(t = year[1] + 0.5, value = mean(value)), by = .(scenario, year)]
  hy <- ser[scenario == "historical", max(year)]
  ## the annual lines meet: each scenario starts from the last historical year
  if (is.finite(hy)) ann <- rbind(ann, ann[scenario == "historical" & year == hy][, .(scenario = setdiff(unique(ann$scenario), "historical"), year, t, value)], fill = TRUE)
  lev <- intersect(names(.esp_scol), unique(ser$scenario)); lev <- c(lev, setdiff(unique(ser$scenario), lev))
  lab <- ifelse(is.na(.esp_scen_label[lev]), lev, .esp_scen_label[lev])
  ser[, scenario := factor(scenario, lev)]; ann[, scenario := factor(scenario, lev)]
  cols <- setNames(ifelse(is.na(.esp_scol[lev]), "grey50", .esp_scol[lev]), lev)
  p <- ggplot2::ggplot() +
    ggplot2::geom_line(data = ser, ggplot2::aes(t, value, colour = scenario), linewidth = 0.25, alpha = 0.35) +
    ggplot2::geom_line(data = ann[order(scenario, t)], ggplot2::aes(t, value, colour = scenario), linewidth = 1.1) +
    ggplot2::scale_colour_manual(values = cols, labels = setNames(lab, lev), name = NULL) +
    ggplot2::labs(y = "map mean", x = NULL) + wm_theme(base_size = base) +
    ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank(), axis.title.y = ggplot2::element_text(size = base * 0.8))
  if (length(lev) > 1 && is.finite(hy)) p <- p + ggplot2::geom_vline(xintercept = hy + 1, linetype = "dotted", colour = "grey40")
  if (!is.null(mark)) p <- p + ggplot2::geom_vline(xintercept = mark, colour = "firebrick", linewidth = 0.8)
  p
}

.esp_draw <- function() {
  ix <- .esp_index(); v <- input$esp_view_var; m <- input$esp_view_map; req(v, m)
  static <- v %in% c("depth", "hab_all") || startsWith(v, "hab:")
  anom <- identical(input$esp_view_values, "anom") && !static
  base <- .esp_scen_dir(m, input$esp_view_scen)
  dep <- .esp_raster(file.path(base, "depth_used.asc"))
  if (is.na(terra::crs(dep)) || !nzchar(terra::crs(dep))) terra::crs(dep) <- "EPSG:4326"
  water <- dep > 0
  .r <- function(f) { r <- .esp_raster(f); terra::crs(r) <- terra::crs(dep); r }
  hd <- file.path(.esp_root(), m, "habitat")
  hix <- if (file.exists(file.path(hd, "habitat_index.csv"))) fread(file.path(hd, "habitat_index.csv")) else NULL
  if (!is.null(hix)) hix[, area_km2 := as.numeric(gsub(",", ".", area_km2))]
  src <- if (!is.null(hix) && nrow(hix) > 1) sub(",.*$", "", hix$source[2]) else NULL
  ## --- static habitat drivers ---------------------------------------------
  if (v == "depth") {
    d <- .esp_df(terra::ifel(water, dep, NA))
    return(.pr(.esp_gg(d, dep, .esp_fill("depth", name = "Depth (m)")) + ggplot2::labs(title = "Depth", caption = "Ecospace base map (water depth, m).")))
  }
  if (startsWith(v, "hab:")) {
    h <- sub("^hab:", "", v); r <- .r(file.path(hd, paste0(h, ".asc")))
    d <- .esp_df(terra::ifel(r > 0, r, NA))
    a <- if (!is.null(hix)) hix[layer == h, area_km2][1] else NA
    return(.pr(.esp_gg(d, dep, .esp_fill("hab", lim = c(0, 1), name = "Proportion of the cell (square-root scale)", trans = "sqrt", breaks = c(0.01, 0.1, 0.25, 0.5, 1))) +
                   ggplot2::labs(title = .esp_hab_lab[[h]], caption = sprintf("Share of each cell covered by the habitat (%s%s). Blank water = none.",
                                                                              if (!is.null(src)) src else "EUSeaMap", if (is.finite(a)) sprintf("; %s km2 in total", format(round(a), big.mark = ",")) else ""))))
  }
  if (v == "hab_all") {
    hl <- if (!is.null(hix)) setdiff(hix$layer, "depth") else character(0)
    side <- ggplot2::theme()
    pd <- .esp_gg(.esp_df(terra::ifel(water, dep, NA)), dep, .esp_fill("depth", name = "Depth (m)", bar = 6)) + ggplot2::labs(title = "Depth") + side
    if (!length(hl)) return(.pr(pd + ggplot2::labs(caption = "No habitat layers for this base map yet: run 05b with the EUSeaMap geodatabase.")))
    hs <- terra::rast(lapply(file.path(hd, paste0(hl, ".asc")), .r)); names(hs) <- hl
    dom <- terra::ifel(max(hs) > 0, terra::which.max(hs), NA)
    dd <- .esp_df(dom); dd$value <- factor(hl[dd$value], levels = hl, labels = .esp_hab_short[hl])
    pdom <- .esp_gg(dd, dep, ggplot2::scale_fill_manual(values = setNames(.esp_hab_col[hl], .esp_hab_short[hl]), name = NULL, drop = FALSE)) +
      ggplot2::labs(title = "Dominant habitat") + ggplot2::theme(legend.key.width = grid::unit(0.4, "cm"), legend.key.height = grid::unit(0.4, "cm"), legend.text = ggplot2::element_text(size = 9)) +
      ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2))
    long <- data.table::rbindlist(lapply(hl, function(h) { z <- .esp_df(terra::ifel(hs[[h]] > 0, hs[[h]], NA)); if (nrow(z)) z$layer <- h; z }))
    long[, layer := factor(.esp_hab_short[layer], levels = .esp_hab_short[hl])]
    a <- if (!is.null(hix)) hix[match(hl, layer), area_km2] else rep(NA, length(hl))
    levels(long$layer) <- sprintf("%s\n%s km\u00b2", levels(long$layer), trimws(format(round(a), big.mark = ",")))
    pall <- .esp_gg(long, dep, .esp_fill("hab", lim = c(0, 1), name = "Proportion of the cell (square-root scale: small shares stay visible)",
                                         trans = "sqrt", breaks = c(0.01, 0.1, 0.25, 0.5, 1), bar = 12), facet = ~layer, ncol = 4, base = 11) +
      ggplot2::theme(axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(), panel.grid = ggplot2::element_blank(),
                     strip.text = ggplot2::element_text(size = 9.5, face = "bold", lineheight = 0.9))
    return(.pr(patchwork::wrap_plots(pd, pdom, ncol = 2) / pall + patchwork::plot_layout(heights = c(1, 1)) +
                   patchwork::plot_annotation(title = "Habitat drivers (static)",
                                              caption = sprintf("Habitat layers: share of each cell covered by the habitat (%s, EUNIS 2019). Dominant habitat = the class with the largest share.", if (!is.null(src)) src else "EUSeaMap"),
                                              theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 15), plot.caption = ggplot2::element_text(colour = "grey40", hjust = 0)))))
  }
  ## --- environmental drivers ------------------------------------------------
  fixed <- identical(input$esp_view_scale, "fixed") && !anom
  ulab <- function(vv, u) paste0(.esp_vlab(vv), " (", .esp_ulab(u, anom), ")")
  scl <- if (!is.null(input$esp_view_scen) && !input$esp_view_scen %in% c("historical", "hindcast")) .esp_scen_label[[input$esp_view_scen]] else "Historical"
  .lim <- function(rs, vv, iy) if (anom) .esp_sym(rs) else if (fixed) .esp_qlim_all(base, ix, vv) else .esp_q(rs)
  .stack_df <- function(rows, lab) data.table::rbindlist(lapply(seq_len(nrow(rows)), function(i) { z <- .esp_df(.esp_get(base, ix, rows[i], anom)); z$panel <- lab[i]; z }))
  if (.esp_is_all(v)) {
    vars <- .esp_vars_of(ix, v); i1 <- ix[variable == vars[1]][order(time_step)]
    if (identical(input$esp_view_mode, "year")) {
      y <- input$esp_view_year; if (is.null(y) || !y %in% i1$year) y <- min(i1$year)
      ps <- lapply(seq_along(vars), function(j) {
        vv <- vars[j]; iy <- ix[variable == vv & year == y][order(time_step)]
        lab <- if (all(is.na(iy$month))) as.character(y) else month.abb[iy$month]
        d <- .stack_df(iy, lab); d$panel <- factor(d$panel, levels = unique(lab))
        rs <- lapply(seq_len(nrow(iy)), function(i) .esp_get(base, ix, iy[i], anom))
        ## one row block per driver: its 12 months in 2 rows of 6, its own colour bar on the right
        .esp_gg(d, dep, .esp_fill(vv, anom, .lim(rs, vv, iy), name = NULL, bar = 12), facet = ~panel, ncol = 6, base = 10) +
          ggplot2::labs(title = ulab(vv, iy$unit[1])) +
          ggplot2::theme(axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(), panel.grid = ggplot2::element_blank(),
                         panel.spacing = grid::unit(0.15, "lines"), strip.text = ggplot2::element_text(size = 8.5, face = "bold", margin = ggplot2::margin(1, 0, 1, 0)),
                         plot.title = ggplot2::element_text(size = 12, face = "bold", margin = ggplot2::margin(2, 0, 2, 0)),
                         legend.position = "bottom", legend.justification = "right", legend.margin = ggplot2::margin(0, 0, 0, 0),
                         legend.text = ggplot2::element_text(size = 8), legend.title = ggplot2::element_text(size = 9))
      })
      return(.pr(patchwork::wrap_plots(ps, ncol = 1) + patchwork::plot_annotation(title = paste0(.esp_group_title[[v]], ", ", y, " - ", scl),
        caption = if (anom) "Difference from the mean of the same month over all years." else NULL,
        theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 15)))))
    }
    k <- .esp_k(i1)
    y <- i1$year[k]; mo <- i1$month[k]
    ps <- lapply(vars, function(vv) {
      iv2 <- ix[variable == vv]; row <- iv2[year == y & (is.na(month) | month == mo)][1]
      r <- .esp_get(base, ix, row, anom)
      .esp_gg(.esp_df(r), dep, .esp_fill(vv, anom, .lim(list(r), vv, row), name = ulab(vv, row$unit), bar = 5), base = 11) +
        ggplot2::labs(title = .esp_vlab(vv))
    })
    return(.pr(patchwork::wrap_plots(ps, ncol = 2) + patchwork::plot_annotation(title = paste0(.esp_group_title[[v]], ", ", .esp_when(y, mo), " - ", scl),
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 15)))))
  }
  iv <- ix[variable == v][order(time_step)]
  if (identical(input$esp_view_mode, "year")) {   # the 12 months of one year, one colour scale
    y <- input$esp_view_year; if (is.null(y) || !y %in% iv$year) y <- min(iv$year)
    iy <- iv[year == y]
    mu <- vapply(seq_len(nrow(iy)), function(i) terra::global(.esp_get(base, ix, iy[i], anom), "mean", na.rm = TRUE)[1, 1], 0)
    lab <- sprintf("%s  (mean %s%.3g)", if (all(is.na(iy$month))) as.character(y) else month.abb[iy$month], ifelse(anom & mu > 0, "+", ""), mu)
    d <- .stack_df(iy, lab); d$panel <- factor(d$panel, levels = lab)
    rs <- lapply(seq_len(nrow(iy)), function(i) .esp_get(base, ix, iy[i], anom))
    return(.pr(.esp_gg(d, dep, .esp_fill(v, anom, .lim(rs, v, iy), name = ulab(v, iv$unit[1])), facet = ~panel, ncol = 4, base = 11) +
                   ggplot2::labs(title = paste0(.esp_vlab(v), ", ", y, " - ", scl),
                                 caption = if (anom) "Difference from the mean of the same month over all years (red = warmer / higher)." else "Monthly maps; one colour scale for all panels.")))
  }
  k <- .esp_k(iv)
  r <- .esp_get(base, ix, iv[k], anom)
  rng <- .lim(list(r), v, iv[k])
  pm <- .esp_gg(.esp_df(r), dep, .esp_fill(v, anom, rng, name = ulab(v, iv$unit[k]))) +
    ggplot2::labs(title = paste0(.esp_vlab(v), ", ", .esp_when(iv$year[k], iv$month[k]), " - ", scl),
                  subtitle = sprintf("map mean %.3g, range %.3g to %.3g", terra::global(r, "mean", na.rm = TRUE)[1, 1], terra::global(r, "min", na.rm = TRUE)[1, 1], terra::global(r, "max", na.rm = TRUE)[1, 1]))
  ps <- .esp_series_plot(m, v, mark = if (is.na(iv$month[k])) iv$year[k] + 0.5 else iv$year[k] + (iv$month[k] - 0.5) / 12)
  .pr(if (is.null(ps)) pm else patchwork::wrap_plots(pm, ps, ncol = 1, heights = c(3, 1.3)) +
          patchwork::plot_annotation(caption = "Lower panel: mean of each monthly map (thin) and annual mean (thick), historical and climate scenarios; red line = the month shown."))
}
output$esp_view_plot <- renderPlot(res = 96, height = function() {
  w <- session$clientData$output_esp_view_plot_width; if (is.null(w) || w < 100) w <- 1000
  round(w * .esp_hratio())
}, {
  tryCatch(.esp_draw(), error = function(e) {
    if (!grepl("margins too large|invalid graphics state|plot region too large", conditionMessage(e))) stop(e)
    graphics::par(mar = c(0, 0, 0, 0)); graphics::plot.new()
    graphics::text(0.5, 0.5, "Too little space for these maps: make the window wider,\nor show one driver or one month.", cex = 1.1)
  })
})
.esp_fig_size <- function() c(1300, round(1300 * .esp_hratio()))   # same proportions as on screen
output$dl_esp_fig <- downloadHandler(
  filename = function() paste0("ecospace_", gsub("[^A-Za-z0-9_]", "_", input$esp_view_var), "_", if (identical(input$esp_view_mode, "year")) input$esp_view_year else "month",
                               if (identical(input$esp_view_values, "anom")) "_anomaly" else "", ".png"),
  content = function(file) {
    sz <- .esp_fig_size()
    grDevices::png(file, width = sz[1], height = sz[2], res = 110)
    on.exit(grDevices::dev.off())
    .esp_draw()
  })
## all the .asc files of the base map shown (+ depth_used.asc and the index)
output$dl_esp_zip <- downloadHandler(
  filename = function() paste0("ecospace_drivers_", input$esp_view_map, if (!is.null(input$esp_view_scen) && !input$esp_view_scen %in% c("historical", "hindcast")) paste0("_", input$esp_view_scen), ".zip"),
  content = function(file) {
    d <- .esp_scen_dir(input$esp_view_map, input$esp_view_scen)
    if (!dir.exists(d)) stop("No maps for this base map - run 05b first.")
    old <- setwd(d); on.exit(setwd(old))
    f <- list.files(".", recursive = TRUE)
    if (requireNamespace("zip", quietly = TRUE)) zip::zip(file, f) else utils::zip(file, f, flags = "-q")
  })
## --- Climate scenarios of the drivers (05s): annual area means ------------
.scn_series <- reactive({
  run_state()
  d <- file.path(.inputs_run_dir(), "environment")
  fs <- file.path(d, "scenarios", "environment_scenarios_annual.csv"); fh <- file.path(d, "environment_timeseries_annual.csv")
  if (!file.exists(fs)) return(NULL)
  s <- tryCatch(fread(fs), error = function(e) NULL); if (is.null(s) || !nrow(s)) return(NULL)
  h <- if (file.exists(fh)) tryCatch(fread(fh), error = function(e) NULL) else NULL
  hm <- if (file.exists(file.path(d, "environment_timeseries_monthly.csv")))
    tryCatch(fread(file.path(d, "environment_timeseries_monthly.csv"))[, .(value = mean(value)), by = .(variable, year)], error = function(e) NULL) else NULL
  rbind(if (!is.null(hm)) hm[variable %in% s$variable, .(scenario = "historical", variable, year, value)],
        s[, .(scenario, variable, year, value)])
})
## scenarios made before the bias adjustment (no continuity file) or older than the hindcast
.scn_stale <- reactive({
  run_state(); d <- file.path(.inputs_run_dir(), "environment")
  fs <- file.path(d, "scenarios", "environment_scenarios_annual.csv"); if (!file.exists(fs)) return(NULL)
  if (!file.exists(file.path(d, "scenarios", "environment_scenarios_continuity.csv")))
    return("These scenarios were made before the bias adjustment, so they still jump from the historical series. Tick the scenarios in card 5 and run step 5 again.")
  fh <- file.path(d, "environment_timeseries_annual.csv")
  if (file.exists(fh) && file.mtime(fh) > file.mtime(fs) + 60)
    return(paste0("These scenarios (", format(file.mtime(fs), "%d %b %H:%M"), ") are older than the historical series (", format(file.mtime(fh), "%d %b %H:%M"),
                  "). Tick the scenarios in card 5 and run step 5 again."))
  NULL
})
output$esp_scen_ui <- renderUI({
  if (is.null(.scn_series())) return(tags$div(class = "wm-help mt-2", "Climate scenarios: none yet - tick them in card 5 (05 environment) and run 05, then 05b for their Ecospace maps."))
  tagList(tags$h6(class = "mt-3 mb-1", tags$strong("Historical and climate scenarios")),
          if (!is.null(.scn_stale())) tags$div(class = "alert alert-warning py-2 my-1", .scn_stale()),
          plotOutput("esp_scen_plot", height = "560px"),
          tags$div(class = "wm-help", "Figure. Annual mean over the model area: historical (Copernicus) and ISIMIP3b scenarios bias-adjusted to it; each scenario starts from the last historical year."))
})
output$esp_scen_plot <- renderPlot({
  x <- .scn_series(); req(x)
  vs <- unique(x$variable); v <- input$esp_view_var; if (!is.null(v) && v %in% vs) vs <- v
  ulab <- c(temp_surf = "SST (\u00b0C)", temp_bot = "SBT (\u00b0C)", sal_surf = "Salinity (PSU)", npp = "NPP (g C m\u207b\u00b2 d\u207b\u00b9)")
  x <- x[variable %in% vs]
  hy <- x[scenario == "historical", max(year)]
  if (is.finite(hy)) { j <- x[scenario == "historical" & year == hy]                       # each scenario line starts at the last historical year
    x <- rbind(x, data.table::rbindlist(lapply(setdiff(unique(x$scenario), "historical"), function(sc) data.table::copy(j)[, scenario := sc]))) }
  lev <- intersect(names(.esp_scol), unique(x$scenario))
  x[, scenario := factor(scenario, lev)]
  x[, vlab := factor(ifelse(is.na(ulab[variable]), variable, ulab[variable]), levels = unique(ifelse(is.na(ulab[vs]), vs, ulab[vs])))]
  ggplot2::ggplot(x[order(scenario, year)], ggplot2::aes(year, value, colour = scenario)) +
    { if (is.finite(hy)) list(ggplot2::annotate("rect", xmin = -Inf, xmax = hy, ymin = -Inf, ymax = Inf, fill = "grey40", alpha = 0.08),   # see-through: the grid stays visible
                              ggplot2::annotate("text", x = hy, y = Inf, label = "historical  ", hjust = 1, vjust = 1.5, size = 3.5, colour = "grey35")) } +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::facet_wrap(~vlab, scales = "free_y", ncol = min(2, length(vs))) +
    ggplot2::scale_colour_manual(values = .esp_scol[lev], labels = .esp_scen_label[lev], name = NULL) +
    ggplot2::labs(x = NULL, y = NULL) + wm_theme(base_size = 14) +
    ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "bold", hjust = 0),
                   panel.border = ggplot2::element_rect(colour = "grey70", fill = NA))
})
## --- ggplot helpers shared by the explorers --------------------------------
## the shared figure style (shared/figure_style.R), with faint horizontal lines to read values off
.gg_th <- function(base = 12, legend = "bottom") wm_theme(base_size = base, grid = "y", legend = legend) +
  ggplot2::theme(legend.title = ggplot2::element_blank(), plot.caption.position = "plot",
                 plot.caption = ggplot2::element_text(colour = "grey40", size = base - 2, hjust = 0), plot.margin = ggplot2::margin(6, 12, 6, 6))
.gg_msg <- function(txt) ggplot2::ggplot() + ggplot2::annotate("text", x = 0, y = 0, label = txt, size = 4.6, colour = "grey35", lineheight = 1.1) +
  ggplot2::xlim(-1, 1) + ggplot2::theme_void()
.gg_short <- function(v, n = 36) ifelse(nchar(v) > n, paste0(substr(v, 1, n - 1), "…"), v)
## --- Ecospace response functions of the FGs (05c) --------------------------
.resp_dir <- function() file.path(.inputs_run_dir(), "environment", "ecospace_responses")
.resp_pts <- reactive({
  run_state()
  f <- file.path(.resp_dir(), "ecospace_response_points.csv")
  if (!file.exists(f)) return(NULL)
  tryCatch(fread(f), error = function(e) NULL)
})
observe({
  p <- .resp_pts(); d <- input$resp_view_drv
  ch <- if (is.null(p) || is.null(d)) character(0) else unique(p[Driver == d][order(FG_num), paste0(FG_num, " ", FG_name)])
  updateSelectizeInput(session, "resp_view_fg", choices = ch, selected = intersect(isolate(input$resp_view_fg), ch))
})
.resp_sel <- reactive({
  p <- .resp_pts(); d <- input$resp_view_drv
  if (is.null(p) || is.null(d)) return(NULL)
  p <- p[Driver == d & Source == "AquaMaps"]
  p[, lab := paste0(FG_num, " ", FG_name)]
  if (length(input$resp_view_fg)) p <- p[lab %in% input$resp_view_fg]
  p
})
## Values of the drivers in the Ecospace maps (05b): 05c's
## ecospace_driver_distribution.csv for that base map, else read from the
## .asc files (every water cell and month; absolute maps only)
observe({
  m <- .esp_maps(); cur <- isolate(input$resp_view_map)
  updateSelectInput(session, "resp_view_map", choices = if (length(m)) m else c("(no maps yet - run 05b)" = ""),
                    selected = if (!is.null(cur) && cur %in% m) cur else if (length(m)) m[1] else "")
})
observe({
  run_state(); ch <- .esp_scen_choices(input$resp_view_map); cur <- isolate(input$resp_view_scen)
  updateSelectInput(session, "resp_view_scen", choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else "historical")
})
.resp_hist_cache <- new.env()
## all the values of a driver in one folder of maps (cached per folder, driver and date of its index)
.resp_vals <- function(ed, d, last_n = NULL) {
  key <- paste(ed, d, file.mtime(file.path(ed, "ecospace_driver_index.csv")), if (is.null(last_n)) "all" else last_n, sep = "|")
  if (!is.null(.resp_hist_cache[[key]])) return(.resp_hist_cache[[key]])
  x <- tryCatch(if (d == "depth") {
    v <- terra::values(terra::rast(file.path(ed, "depth_used.asc")), mat = FALSE); abs(v[is.finite(v) & v != 0])
  } else {
    ix <- fread(file.path(ed, "ecospace_driver_index.csv"))[variable == d]
    if (!is.null(last_n) && nrow(ix)) ix <- ix[year > max(year) - last_n]
    ## one value per monthly map: its mean over the water cells (05b index)
    if (!nrow(ix) || any(grepl("^relative", ix$unit))) numeric(0) else as.numeric(ix$mean[is.finite(ix$mean)])
  }, error = function(e) numeric(0))
  .resp_hist_cache[[key]] <- x
  x
}
## Histograms on common bins: the historical maps and, when a scenario is
## chosen, that scenario's maps (its future years) on top
.resp_hist <- reactive({
  run_state(); m <- input$resp_view_map; d <- input$resp_view_drv; sc <- input$resp_view_scen
  if (!isTRUE(input$resp_view_hist) || is.null(m) || !nzchar(m) || is.null(d)) return(NULL)
  if (is.null(sc) || !nzchar(sc) || sc == "hindcast") sc <- "historical"
  ## with a scenario: the last 10 years of the historical maps against the
  ## last 10 years of the scenario (the change shows; over all years the
  ## seasonal range hides a shift of ~1 deg C); alone: every historical year
  cmp <- sc != "historical" && d != "depth"
  xh <- .resp_vals(.esp_scen_dir(m, "historical"), d, if (cmp) 10L else NULL)
  xs <- if (cmp) .resp_vals(.esp_scen_dir(m, sc), d, 10L) else numeric(0)
  if (length(xh) < 2 && length(xs) < 2) return(NULL)
  br <- pretty(range(c(xh, xs)), 40)
  sh <- function(x) if (length(x) < 2) rep(NA_real_, length(br) - 1) else { n <- graphics::hist(x, breaks = br, plot = FALSE)$counts; n / sum(n) }
  h <- data.table::data.table(Driver = d, bin_lo = head(br, -1), bin_hi = br[-1], share = sh(xh), share_scen = sh(xs), base_map = m,
                              scen = if (length(xs) >= 2) sc else NA_character_)
  .yrs10 <- function(dd) tryCatch({ y <- range(fread(file.path(dd, "ecospace_driver_index.csv"))$year); c(max(y[1], y[2] - 9), y[2]) }, error = function(e) NULL)
  if (length(xs) >= 2) { attr(h, "years") <- .yrs10(.esp_scen_dir(m, sc)); attr(h, "years_hist") <- .yrs10(.esp_scen_dir(m, "historical")) }
  attr(h, "means") <- c(hist = if (length(xh)) mean(xh) else NA_real_, scen = if (length(xs)) mean(xs) else NA_real_)
  h
})
.resp_ncol <- 4L
output$resp_view_ui <- renderUI({
  p <- .resp_sel()
  n <- if (is.null(p) || !nrow(p)) 1L else data.table::uniqueN(p$FG_num)
  tagList(plotOutput("resp_view_plot", height = paste0(max(260, ceiling(n / .resp_ncol) * 210 + 40), "px")),
          tags$div(class = "wm-help mt-1", tags$em("Figure. "), textOutput("resp_view_caption", inline = TRUE)))
})
output$resp_view_caption <- renderText(.resp_caption())
.resp_draw <- function() {
  p <- .resp_sel()
  if (is.null(p) || !nrow(p))
    return(.gg_msg(if (is.null(.resp_pts())) "No response functions yet: run 05c (tick “05b Ecospace maps + 05c responses” in Run)." else
      "No response function for this driver or FG."))
  h <- .resp_hist()
  p <- data.table::copy(p); labs <- unique(p[order(FG_num), lab]); p[, lab := factor(lab, levels = labs)]
  drv_lab <- c(depth = "Depth (m)", temp_surf = "SST (°C)", temp_bot = "SBT (°C)", sal_surf = "Salinity (PSU)", npp = "NPP (g C m⁻² d⁻¹)")[[input$resp_view_drv]]
  g <- ggplot2::ggplot()
  if (!is.null(h) && nrow(h)) {
    h <- as.data.frame(h); mx <- max(c(h$share, h$share_scen), na.rm = TRUE)
    if (any(is.finite(h$share))) g <- g + ggplot2::geom_rect(data = h[is.finite(h$share), ], ggplot2::aes(xmin = bin_lo, xmax = bin_hi, ymin = 0, ymax = share / mx), fill = "grey82")
    if (any(is.finite(h$share_scen))) g <- g + ggplot2::geom_rect(data = h[is.finite(h$share_scen), ], ggplot2::aes(xmin = bin_lo, xmax = bin_hi, ymin = 0, ymax = share_scen / mx), fill = "#d73027", alpha = 0.35)
    mm <- attr(h, "means")
    if (!is.null(mm) && is.finite(mm[["scen"]]))
      g <- g + ggplot2::geom_vline(xintercept = mm[["hist"]], colour = "grey35", linetype = "dashed", linewidth = 0.7) +
        ggplot2::geom_vline(xintercept = mm[["scen"]], colour = "#d73027", linetype = "dashed", linewidth = 0.7)
  }
  g + ggplot2::geom_line(data = p[order(lab, x)], ggplot2::aes(x, y), colour = "#1f77b4", linewidth = 1.1) +
    ggplot2::facet_wrap(~lab, ncol = min(.resp_ncol, length(labs)), labeller = ggplot2::labeller(lab = function(v) .gg_short(v, 34))) +
    ggplot2::scale_y_continuous(limits = c(0, 1.05), breaks = c(0, 0.5, 1), expand = c(0, 0)) +
    ggplot2::labs(x = drv_lab, y = "Relative capacity", title = paste0("Response functions: ", drv_lab)) +
    .gg_th(12) + ggplot2::theme(panel.spacing = ggplot2::unit(10, "pt"))
}
## caption under the figure (what the curves and bars are)
.resp_caption <- reactive({
  h <- .resp_hist(); d <- input$resp_view_drv
  drv_lab <- c(depth = "depth", temp_surf = "SST", temp_bot = "SBT", sal_surf = "salinity", npp = "NPP")[d]
  base <- paste0("Blue: AquaMaps response function of each FG (relative habitat capacity, maximum 1) to ", drv_lab, ".")
  hl <- if (!is.null(h) && nrow(h)) {
    yy <- attr(h, "years"); yh <- attr(h, "years_hist"); mm <- attr(h, "means")
    if (!is.na(h$scen[1]))
      paste0(" Grey: monthly means of the historical maps ", if (length(yh)) paste0(yh[1], "-", yh[2]), "; red: ", .esp_scen_label[[h$scen[1]]],
             if (length(yy)) paste0(" ", yy[1], "-", yy[2]), " (base map ", h$base_map[1], "); dashed lines: their means (change ",
             sprintf("%+.2f", mm[["scen"]] - mm[["hist"]]), "). Bars scaled so the tallest is 1.")
    else if (d == "depth") paste0(" Grey: depth of the water cells of the base map ", h$base_map[1], " (tallest bar = 1).")
    else paste0(" Grey: monthly means of the historical Ecospace maps (base map ", h$base_map[1], "; tallest bar = 1).")
  } else if (isTRUE(input$resp_view_hist)) " No Ecospace map values for this driver: run 05b with absolute values." else ""
  paste0(base, hl)
})
output$resp_view_plot <- renderPlot(.resp_draw(), res = 96)
output$dl_resp_fig <- downloadHandler(
  filename = function() paste0("ecospace_responses_", input$resp_view_drv, ".png"),
  content = function(file) {
    p <- .resp_sel(); n <- if (is.null(p) || !nrow(p)) 1 else data.table::uniqueN(p$FG_num)
    grDevices::png(file, width = 1600, height = max(500, ceiling(n / .resp_ncol) * 380 + 80), res = 130)
    on.exit(grDevices::dev.off())
    print(.resp_draw())
  })
output$dl_resp_zip <- downloadHandler(
  filename = function() "ecospace_response_functions.zip",
  content = function(file) {
    d <- .resp_dir(); if (!dir.exists(d)) stop("No response functions - run 05c first.")
    old <- setwd(d); on.exit(setwd(old))
    f <- list.files(".", pattern = "\\.(csv|png)$")
    if (requireNamespace("zip", quietly = TRUE)) zip::zip(file, f) else utils::zip(file, f, flags = "-q")
  })
output$ecospace_depth_info <- renderUI({
  f <- ecospace_depth()
  tags$div(class = "wm-help", if (is.na(f)) "Default base map: data/Bathymetry/depth_wmed.asc (1/6 deg)." else paste("Base map:", basename(f)))
})
other_survey <- reactiveVal(NA_character_)
observeEvent(input$other_survey_upload, {
  dest <- file.path(.survey_dir, paste0("other_survey_", gsub("[^A-Za-z0-9_.-]", "_", input$other_survey_upload$name)))
  dir.create(.survey_dir, recursive = TRUE, showWarnings = FALSE)
  file.copy(input$other_survey_upload$datapath, dest, overwrite = TRUE)
  x <- tryCatch(fread(dest), error = function(e) NULL)
  if (!is.null(x)) data.table::setnames(x, tolower(trimws(names(x))))
  if (is.null(x) || !"year" %in% names(x) || !any(c("species", "fg_name") %in% names(x)) || !any(c("biomass_t_km2", "biomass", "density_t_km2", "density") %in% names(x))) {
    showNotification("The survey csv needs columns species (or fg_name), year and biomass_t_km2 (optional: overwrite, area_km2, reference).", type = "error"); return() }
  other_survey(normalizePath(dest))
  .ow <- if ("overwrite" %in% names(x)) !(tolower(trimws(as.character(x$overwrite))) %in% c("false", "f", "no", "n", "0")) else rep(TRUE, nrow(x))
  showNotification(sprintf("Survey biomass: %d rows (%d replace, %d fill gaps), %s.", nrow(x), sum(.ow), sum(!.ow),
                           paste(range(x$year, na.rm = TRUE), collapse = "-")), duration = 6)
})
output$other_survey_info <- renderUI({
  f <- other_survey()
  if (is.na(f)) return(NULL)
  tags$div(class = "wm-help", "Survey biomass: ", tags$strong(sub("^other_survey_", "", basename(f))), " ",
           actionLink("other_survey_reset", "remove"))
})
observeEvent(input$other_survey_reset, other_survey(NA_character_))
output$dl_other_survey_template <- downloadHandler("survey_biomass_template.csv", function(file)
  writeLines(c("species,fg_name,year,biomass_t_km2,overwrite,area_km2,reference",
               "Diplodus sargus,,1995,0.12,TRUE,,visual census (example: replaces this species in 1995)",
               ",Groupers,2000,0.05,FALSE,,literature (example: whole FG; only if no other biomass in 2000)"), file))
observeEvent(input$fg_upload, {   # an uploaded csv is kept next to the run files so the run can read it
  dest <- file.path(.run_dir, paste0("uploaded_", gsub("[^A-Za-z0-9_.-]", "_", input$fg_upload$name)))
  file.copy(input$fg_upload$datapath, dest, overwrite = TRUE)
  fg_path(dest)
})
fg_table <- reactive({
  f <- fg_path()
  if (is.na(f) || !file.exists(f)) return(list(error = paste("File not found:", f)))
  x <- tryCatch(fread(f, encoding = "UTF-8"), error = function(e) NULL)
  if (is.null(x)) return(list(error = paste("Could not read", basename(f))))
  need <- c("FG_number", "FG_name", "species")
  if (!all(need %in% names(x))) return(list(error = paste0(basename(f), " is missing column(s): ", paste(setdiff(need, names(x)), collapse = ", "),
                                                         ". Columns found: ", paste(names(x), collapse = ", "))))
  list(data = x, path = f)
})
## Card 2: the FG file summary (stats, checks) and one table, by FG or by
## species (.fg_sum()$table / the species table), filtered by FG and search.
.fg_sum <- reactive({
  ft <- fg_table()
  if (!is.null(ft$error)) return(list(top = tags$div(class = "alert alert-danger py-2 small mb-0", ft$error), table = NULL))
  x <- data.table::copy(ft$data)
  has_group <- "FG_group" %in% names(x)
  ## q: the FG file's own q column; where empty, the q the last run used
  ## (biomass/catchability_q_by_species.csv)
  .qf <- file.path(.inputs_run_dir(), "biomass", "catchability_q_by_species.csv")
  if (file.exists(.qf)) {
    .qs <- tryCatch(unique(fread(.qf)[, .(species = ScientificName, q_run = q_resolved)], by = "species"), error = function(e) NULL)
    if (!is.null(.qs)) {
      if (!"q" %in% names(x)) x[, q := NA_real_]
      x[, q := suppressWarnings(as.numeric(q))]
      x[, q_run := .qs$q_run[match(trimws(species), .qs$species)]]
      x[is.na(q), q := q_run][, q_run := NULL]
    }
  }
  has_q <- "q" %in% names(x)
  x[, FG_number := suppressWarnings(as.numeric(FG_number))]
  fg <- x[!is.na(FG_number), .(FG_name = paste(unique(FG_name), collapse = " / "),
                               FG_group = if (has_group) paste(unique(stats::na.omit(FG_group)), collapse = " / ") else NA_character_,
                               n_species = data.table::uniqueN(species),
                               q = if (has_q) { v <- suppressWarnings(as.numeric(q)); v <- v[is.finite(v)]
                                                if (!length(v)) NA_character_ else if (length(unique(v)) == 1) format(v[1], digits = 3)
                                                else paste0(format(min(v), digits = 2), "-", format(max(v), digits = 2)) } else NA_character_),
          by = FG_number][order(FG_number)]
  ## Checks: one name per FG number, each species in one FG only, no gaps in the numbers
  multi_name <- fg[grepl(" / ", FG_name), FG_number]
  ## Multistanza: two or more FGs made of the same single species (e.g.
  ## hake juv./adult). Their biomass, Z and the split between stanzas should
  ## come from a stock assessment (GFCM SAF), not from the survey alone.
  sp_fg <- unique(x[!is.na(FG_number) & !is.na(species) & nzchar(species), .(FG_number, species = trimws(species))])
  one_sp <- sp_fg[, .(n = .N, species = species[1]), by = FG_number][n == 1]
  ms <- one_sp[, .(stanzas = list(sort(FG_number)), n_fg = .N), by = species][n_fg > 1]
  fg[, stanza := NA_character_]
  for (k in seq_len(nrow(ms))) {
    st <- ms$stanzas[[k]]
    fg[FG_number %in% st, stanza := paste0("stanza ", match(FG_number, st), "/", length(st))]
  }
  saf_sp <- tryCatch({
    f <- file.path(.pcloud_dir, "data", "fisheries", "GFCM_SAF", "gfcm_saf_stock_assessments_ALL.csv")
    if (file.exists(f)) unique(fread(f, select = "species")$species) else character(0)
  }, error = function(e) character(0))
  ms[, has_saf := species %in% saf_sp]
  sp2 <- x[!is.na(species) & nzchar(species), .(n = data.table::uniqueN(FG_number)), by = species][n > 1, species]
  sp2 <- setdiff(sp2, ms$species)                                  # shared species that are not a multistanza group
  gaps <- setdiff(seq(min(fg$FG_number), max(fg$FG_number)), fg$FG_number)
  warn <- c(if (length(multi_name)) paste("FG number(s) with more than one FG_name:", paste(multi_name, collapse = ", ")),
            if (length(sp2)) paste0(length(sp2), " species in more than one FG (", paste(head(sp2, 3), collapse = ", "),
                                    if (length(sp2) > 3) ", ...", ") outside a multistanza group - each species should be in one FG only"),
            if (length(gaps)) paste("Missing FG number(s):", paste(gaps, collapse = ", ")))
  stat <- function(label, value, note = NULL)
    column(3, tags$div(class = "wm-stat", tags$div(class = "l", label), tags$div(class = "v", value), if (!is.null(note)) tags$div(class = "n", note)))
  ## Species with biomass in the last run / species in the FG file (01 writes
  ## fg_species_coverage.csv); refreshed when a run finishes.
  run_state()
  .cov_f <- file.path(.inputs_run_dir(), "biomass", "fg_species_coverage.csv")
  cov <- if (file.exists(.cov_f)) tryCatch(fread(.cov_f), error = function(e) NULL) else NULL
  has_cov <- !is.null(cov) && all(c("FG_num", "coverage", "coverage_survey") %in% names(cov))
  if (has_cov) fg <- merge(fg, cov[, .(FG_number = as.numeric(FG_num), coverage, coverage_survey, species_without_biomass)], by = "FG_number", all.x = TRUE)
  ## Ecopath B of each FG in the last run (Ecopath_B sheet) and where it
  ## comes from, read from its Reference column
  .wbf <- file.path(.inputs_run_dir(), "ecopath_ecosim_inputs.xlsx")
  eb <- if (file.exists(.wbf)) tryCatch(data.table::as.data.table(openxlsx::read.xlsx(.wbf, "Ecopath_B", check.names = FALSE, sep.names = " ")), error = function(e) NULL) else NULL
  has_b <- !is.null(eb) && all(c("FG_num", "Biomass") %in% names(eb))
  if (has_b) {
    .src_class <- function(ref, b, ee) {
      r <- tolower(sub(" \\|.*$", "", ifelse(is.na(ref), "", ref)))
      out <- data.table::fcase(grepl("^manual density", r), "Manual density",
                   grepl("^medias", r), "MEDIAS (acoustic survey)",
                   grepl("^medits", r), "MEDITS (trawl survey)",
                   grepl("stock assessment|iccat|gfcm saf|ram legacy|star", r), "Stock assessment",
                   grepl("cobalt|isimip|copernicus|seapodym|maredat|plankton|phyto|detritus", r), "Plankton model / data",
                   grepl("habitat|euseamap|emodnet|mediseh|meadow|seagrass|coralligenous|gorgonian", r), "Habitat map x density",
                   grepl("abundance|sighting|accobams|forcada|megafauna|whale|dolphin|turtle|seabird|seal", r), "Megafauna survey (literature)",
                   grepl("manual", r), "Manual density",
                   nzchar(r), "Literature / other",
                   default = NA_character_)
      out[!is.finite(b) & is.finite(ee)] <- "Estimated by Ecopath (EE)"
      out[!is.finite(b) & !is.finite(ee)] <- "No biomass"
      out
    }
    .b <- suppressWarnings(as.numeric(eb$Biomass)); .ee <- if ("EE_input" %in% names(eb)) suppressWarnings(as.numeric(eb$EE_input)) else rep(NA_real_, nrow(eb))
    ebx <- data.table::data.table(FG_number = as.numeric(eb$FG_num), B = .b,
                      B_source = .src_class(if ("Reference" %in% names(eb)) as.character(eb$Reference) else NA_character_, .b, .ee),
                      B_ref = if ("Reference" %in% names(eb)) as.character(eb$Reference) else NA_character_)
    fg <- merge(fg, ebx, by = "FG_number", all.x = TRUE)
    fg[is.na(B_source), B_source := "No biomass"]
  }
  .fmt_b2 <- function(v) ifelse(!is.finite(v), "-", ifelse(v >= 0.01, formatC(v, format = "fg", digits = 3), formatC(v, format = "e", digits = 2)))
  ## B without q of the FG = sum of its species without q (last run)
  .spq <- .sp_q()
  has_bq <- !is.null(.spq) && "B_without_q_t_km2" %in% names(.spq) && any(is.finite(.spq$B_without_q_t_km2))
  if (has_bq) {
    .bq <- data.table::as.data.table(.spq)[, .(B_noq = if (any(is.finite(B_without_q_t_km2))) sum(B_without_q_t_km2, na.rm = TRUE) else NA_real_), by = FG_num]
    fg <- merge(fg, .bq[, .(FG_number = as.numeric(FG_num), B_noq)], by = "FG_number", all.x = TRUE)
  }
  fsel <- .or(input$fw_fg, "")
  rows_i <- if (nzchar(fsel)) which(fg$FG_number == as.numeric(fsel)) else seq_len(nrow(fg))
  srch <- tolower(trimws(.or(input$fw_search, "")))
  if (nzchar(srch)) rows_i <- rows_i[grepl(srch, tolower(fg$FG_name[rows_i]), fixed = TRUE) |
                                       fg$FG_number[rows_i] %in% x[grepl(srch, tolower(species), fixed = TRUE), FG_number]]
  rows <- lapply(rows_i, function(i)
    tags$tr(class = if (!is.na(fg$stanza[i])) "wm-stanza" else NULL,
            title = if (!is.na(fg$stanza[i])) "Multistanza group: biomass, Z and the stanza split from the stock assessment" else NULL,
            tags$td(fg$FG_number[i]),
            tags$td(fg$FG_name[i], if (!is.na(fg$stanza[i])) tags$span(class = "badge wm-stanza-badge ms-1", fg$stanza[i])), if (has_group) tags$td(fg$FG_group[i]), tags$td(fg$n_species[i]),
            if (has_cov) tags$td(title = if (!is.na(fg$species_without_biomass[i]) && nzchar(fg$species_without_biomass[i])) paste("No biomass:", fg$species_without_biomass[i]) else NULL,
                                 fg$coverage[i]),
            if (has_cov) tags$td(fg$coverage_survey[i]),
            if (has_b) tags$td(.fmt_b2(fg$B[i])),
            if (has_bq) tags$td(.fmt_b2(fg$B_noq[i])),
            if (has_b) tags$td(title = if (!is.na(fg$B_ref[i])) substr(fg$B_ref[i], 1, 400) else NULL,
                               class = if (fg$B_source[i] %in% c("No biomass")) "text-danger" else NULL, fg$B_source[i]),
            if (has_q) tags$td(if (is.na(fg$q[i])) "-" else fg$q[i])))
  list(top = tagList(
    fluidRow(
      stat("File", basename(ft$path), format(file.mtime(ft$path), "edited %d %b %Y, %H:%M")),
      stat("Functional groups", nrow(fg), paste0("FG ", min(fg$FG_number), "-", max(fg$FG_number))),
      stat("Species", data.table::uniqueN(x$species),
           if (sum(fg$n_species) != data.table::uniqueN(x$species)) "unique species; a multistanza species is in two FGs but counted once" else NULL),
      if (has_b) stat("FGs with Ecopath B (last run)", paste0(fg[is.finite(B), .N], "/", nrow(fg)),
                      paste0(fg[B_source == "Estimated by Ecopath (EE)", .N], " estimated by Ecopath (EE), ",
                             fg[B_source == "No biomass", .N], " without biomass")),
      if (has_cov) {
        ## unique species (01 writes the totals); older runs: species in the
        ## FG file minus those without biomass in every FG they are in
        .tf <- file.path(dirname(.cov_f), "fg_species_coverage_totals.csv")
        .tot <- if (file.exists(.tf)) tryCatch(fread(.tf), error = function(e) NULL) else NULL
        if (is.null(.tot) || !nrow(.tot)) {
          .nm <- table(x$species)
          .wo <- table(unlist(strsplit(cov$species_without_biomass[!is.na(cov$species_without_biomass)], "; ", fixed = TRUE)))
          .never <- sum(names(.wo) %in% names(.nm) & as.integer(.wo[names(.wo)]) >= as.integer(.nm[names(.wo)]), na.rm = TRUE)
          .tot <- data.table::data.table(n_species = data.table::uniqueN(x$species), n_with_biomass = data.table::uniqueN(x$species) - .never,
                                         n_observed_survey = NA_integer_)
        }
        stat("With biomass (last run)", paste0(.tot$n_with_biomass, "/", .tot$n_species),
             paste0(if (is.finite(.tot$n_observed_survey)) paste0(.tot$n_observed_survey, " observed in the surveys; ") else "",
                    "unique species; ", format(file.mtime(.cov_f), "%d %b %H:%M")))
      }),
    if (length(warn)) tags$div(class = "alert alert-warning py-2 small mt-2 mb-2", lapply(warn, function(w) tags$div(w))),
    if (nrow(ms)) tags$div(class = "alert alert-info py-2 small mt-2 mb-2",
      tags$strong(sprintf("Multistanza group(s) (%d): ", nrow(ms))),
      "FGs made of the same single species (highlighted below). Their biomass, Z (P/B) and the split between stanzas should come from the stock assessment of that species, with the survey giving the trend.",
      tags$ul(class = "mb-0 mt-1", lapply(seq_len(nrow(ms)), function(k) {
        st <- ms$stanzas[[k]]
        tags$li(tags$em(ms$species[k]), ": ", paste(paste(st, fg$FG_name[match(st, fg$FG_number)]), collapse = " + "), " - ",
                if (ms$has_saf[k]) tags$span(class = "text-success", "GFCM stock assessment available")
                else tags$span(class = "text-danger", "no GFCM stock assessment found (gfcm_saf_stock_assessments_ALL.csv) - the stanza split rests on the survey only"))
      }))),
    tags$style(HTML(".wm-stanza td { background: #fff4e0 !important; } .wm-stanza-badge { background: #e8a33d; color: #fff; font-weight: 500; }"))),
  table = tags$div(class = "wm-fg-table mt-2",
      tags$table(class = "table table-sm table-striped",
        tags$thead(tags$tr(tags$th("FG_number"), tags$th("FG_name"), if (has_group) tags$th("FG_group"), tags$th("N species"),
                           if (has_cov) tags$th(title = "Species with biomass in the last run / species in the FG file (hover a value for the species without biomass)", "With biomass"),
                           if (has_cov) tags$th(title = "Species observed by MEDITS/MEDIAS in the Ecopath years / species in the FG file", "Observed in survey"),
                           if (has_b) tags$th(title = "Ecopath B of the FG in the last run (Ecopath_B sheet, mean of the Ecopath years) - with catchability q", "B with q (t/km\u00b2)"),
                           if (has_bq) tags$th(title = "The same without catchability (sum of its species without q; FGs whose B is not a MEDITS value: unchanged)", "B without q (t/km\u00b2)"),
                           if (has_b) tags$th(title = "Where the FG's Ecopath B comes from (hover a value for the full reference)", "B source"),
                           if (has_q) tags$th(title = "Catchability q of the FG's species (column q of the FG file; range when they differ)", "q"))),
        tags$tbody(rows))))
})
output$fg_summary <- renderUI(.fg_sum()$top)
output$fg_table_view <- renderUI({
  if (identical(input$fw_view, "sp")) tagList(uiOutput("fw_sp_note"), tags$div(class = "wm-fg-table", tableOutput("fw_sp_table")))
  else .fg_sum()$table
})

## Coastal state of each GSA - the same table as GSA_COASTAL_STATE in 02_fisheries.R
.gsa_state <- c("1" = "Spain", "2" = "Spain", "3" = "Morocco", "4" = "Algeria", "5" = "Spain", "6" = "Spain",
                "7" = "France", "8" = "France", "9" = "Italy", "10" = "Italy", "11" = "Italy", "12" = "Tunisia")
.unsurveyed <- c(3, 4, 12)
## Expected minutes per script (01..05): the median of the last 5 runs
## started from this page on this laptop (out_dir/.qmd_run/step_times.csv,
## filled from the "--- Step i/7 done in x min" lines at the end of every
## run). Until a script has run here, the times of the Windows run of
## 2026-10-29 are used. 01 is slower the first time after a change of GSAs
## (bathymetry download).
.step_min_default <- c(6.8, 11.7, 4.9, 5.1, 15, 2, 1.6, 45)   # 05: a rerun with the years cached; the first run takes hours; 05b: minutes; 8 = 05 with climate scenarios (05s runs inside 05)
## 05 runs FIRST (before 01) when the phytoplankton comes from it
## (PHYTO_SOURCE = "copernicus") and 01 or 03 runs and its outputs are
## missing, even if it is not ticked (run_pipeline_demo.R does the same)
.with_auto05 <- function(steps, phyto = "copernicus") {
  if (identical(phyto, "copernicus") && any(c(1, 3) %in% steps) && !5 %in% steps && !is.na(.out_dir) &&
      !file.exists(file.path(.out_dir, "environment", "environment_timeseries_annual.csv"))) c(5, steps) else steps
}
## the scenarios of a run (settings file of that run): 05 takes much longer with them
.scen_in_settings <- function() any(grepl('^ENV_SCENARIOS\\s*<-\\s*c\\(\\s*"', .settings_lines()))
.step_names <- c("01 biomass", "02 fisheries", "03 P/B, Q/B", "04 diets", "05 environment", "05b Ecospace maps + 05c responses", "06 diagnostics")

## --- Custom region from an uploaded shapefile / polygon file ---------------
custom_shape <- reactiveVal(NULL)   # list(path, sf) of the uploaded region
## Built-in example region: the Mediterranean cetacean migration corridor
## (Real Decreto 699/2018; WMed-EwEbuilder/example_regions/README.md)
observeEvent(input$custom_example, {
  f <- file.path(.git_dir, "WMed-EwEbuilder", "example_regions", "cetacean_migration_corridor_RD699_2018.shp")
  if (!file.exists(f)) { showNotification(paste("Example file not found:", f), type = "error"); return() }
  g <- tryCatch(sf::st_transform(sf::st_read(f, quiet = TRUE), 4326), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
  if (is.null(g)) return()
  updateTextInput(session, "area_name", value = "cetacean_corridor")
  custom_shape(list(path = normalizePath(f), sf = g))
  tmp <- tempfile(fileext = ".geojson"); sf::st_write(sf::st_geometry(g), tmp, quiet = TRUE)
  session$sendCustomMessage("wm-custom-shape", list(geojson = paste(readLines(tmp, warn = FALSE), collapse = "")))
  showNotification("Example region loaded: Mediterranean cetacean migration corridor (area name 'cetacean_corridor').", type = "message")
})
observeEvent(input$custom_shp, {
  up <- input$custom_shp
  name <- gsub("[^A-Za-z0-9_-]", "_", if (nzchar(input$area_name)) input$area_name else "custom_region")
  dest <- file.path(.base_out, "shapefiles", "custom", name)   # kept in the main output folder, one folder per region
  ## Files from earlier uploads for this region are kept, so the parts of a
  ## shapefile can also be uploaded one after the other.
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  for (i in seq_len(nrow(up))) {
    if (grepl("\\.zip$", up$name[i], ignore.case = TRUE)) utils::unzip(up$datapath[i], exdir = dest, junkpaths = TRUE)
    else file.copy(up$datapath[i], file.path(dest, up$name[i]), overwrite = TRUE)
  }
  ## macOS zips carry "._name" / __MACOSX copies that are not real files
  junk <- list.files(dest, "^\\._", full.names = TRUE, all.files = TRUE)
  if (length(junk)) unlink(junk)
  all_f <- list.files(dest, full.names = TRUE)
  stem <- tolower(tools::file_path_sans_ext(basename(all_f))); ext <- tolower(tools::file_ext(all_f))
  shp <- all_f[ext == "shp"]
  if (length(shp)) {
    ## the shapefile whose .shx and .dbf are also there (same name, any case)
    ok <- vapply(shp, function(x) all(c("shx", "dbf") %in% ext[stem == tolower(tools::file_path_sans_ext(basename(x)))]), logical(1))
    if (!any(ok)) {
      have <- sort(unique(ext[stem == tolower(tools::file_path_sans_ext(basename(shp[1])))]))
      showNotification(paste0("Shapefile '", basename(shp[1]), "': found ", paste0(".", have, collapse = ", "),
                              "; still missing ", paste0(".", setdiff(c("shx", "dbf"), have), collapse = " and "),
                              " (with the same name). Upload the missing part(s), or all parts together, or a .zip."),
                       type = "error", duration = 12)
      return()
    }
    f <- shp[ok][1]
  } else {
    f <- all_f[ext %in% c("geojson", "json", "gpkg", "kml")][1]
    if (is.na(f)) { showNotification("No .shp, .geojson, .gpkg or .kml found in the upload.", type = "error"); return() }
  }
  if (grepl("\\.shp$", f, ignore.case = TRUE) && !"prj" %in% ext[stem == tolower(tools::file_path_sans_ext(basename(f)))])
    showNotification("No .prj file: coordinates are assumed to be lon/lat (WGS84).", type = "warning", duration = 8)
  g <- tryCatch(sf::st_read(f, quiet = TRUE), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
  if (is.null(g)) return()
  if (is.na(sf::st_crs(g))) sf::st_crs(g) <- 4326 else g <- sf::st_transform(g, 4326)
  g <- g[!sf::st_is_empty(g), ]
  custom_shape(list(path = normalizePath(f), sf = g))
  tmp <- tempfile(fileext = ".geojson"); sf::st_write(sf::st_geometry(g), tmp, quiet = TRUE)
  session$sendCustomMessage("wm-custom-shape", list(geojson = paste(readLines(tmp, warn = FALSE), collapse = "")))
})

## --- Area summary cards ---------------------------------------------------
output$area_summary <- renderUI({
  stat <- function(label, value, note = NULL, warn = FALSE)
    column(3, tags$div(class = paste("wm-stat", if (warn) "warn"),
                       tags$div(class = "l", label), tags$div(class = "v", value),
                       if (!is.null(note)) tags$div(class = "n", note)))
  if (identical(input$area_mode, "custom") && identical(input$custom_type, "shapefile")) {
    cs <- custom_shape()
    if (is.null(cs)) return(tags$div(class = "alert alert-secondary mb-0", "Upload the region file to see it on the map."))
    a <- suppressWarnings(as.numeric(sum(sf::st_area(cs$sf)))) / 1e6
    bb <- sf::st_bbox(cs$sf)
    return(fluidRow(
      stat("Region", input$area_name, basename(cs$path)),
      stat("Polygons", nrow(cs$sf), "one model area each"),
      stat("Polygon area", paste(format(round(a, -2), big.mark = ","), "km\u00b2"), "as drawn, land included"),
      stat("Extent", sprintf("%.1f-%.1f\u00b0E", bb["xmin"], bb["xmax"]), sprintf("%.1f-%.1f\u00b0N", bb["ymin"], bb["ymax"]))))
  }
  if (identical(input$area_mode, "custom")) {
    b <- c(input$bbox_xmin, input$bbox_xmax, input$bbox_ymin, input$bbox_ymax)
    ok <- all(is.finite(b)) && b[2] > b[1] && b[4] > b[3]
    km2 <- if (ok) (b[2] - b[1]) * 111.32 * cos(mean(b[3:4]) * pi / 180) * (b[4] - b[3]) * 110.57 else NA
    return(fluidRow(
      stat("Region", input$area_name),
      stat("Box", if (ok) sprintf("%.1f-%.1f\u00b0E, %.1f-%.1f\u00b0N", b[1], b[2], b[3], b[4]) else "invalid", warn = !ok),
      stat("Box area", if (ok) paste(format(round(km2, -2), big.mark = ","), "km\u00b2") else "-", "rectangle, land included"),
      stat("Scripts", "01-04, 06", "catch from the overlapping GSAs")))
  }
  g <- as.numeric(input$gsas)
  if (!length(g)) return(tags$div(class = "alert alert-danger mb-0", "No GSA selected - click the map or a quick-select button."))
  ## Area: from the depth cells 01 wrote (exact, from the bathymetry) when
  ## the last run covered these GSAs; otherwise the map polygons (whole GSA)
  cells <- model_cells()
  basis <- input$basis
  per_gsa <- if (!is.null(cells)) {
    keep <- if (identical(basis, "medits_10_800")) cells$Depth_min_m >= 10 & cells$Depth_max_m <= 800 else rep(TRUE, nrow(cells))
    tapply(cells$area_km2[keep], cells$AreaID[keep], sum)
  } else NULL
  have <- !is.null(per_gsa) && all(as.character(g) %in% names(per_gsa))
  fmt <- function(x) paste(format(round(x, -2), big.mark = ","), "km\u00b2")
  area_box <- if (have) {
    stat("Model area", fmt(sum(per_gsa[as.character(g)])),
         if (identical(basis, "medits_10_800")) "MEDITS strata 10-800 m, from the bathymetry (01)" else "whole GSA, coast to bottom (01)")
  } else if (identical(basis, "whole_gsa") && !is.null(.gsa_km2)) {
    stat("Model area", paste0("\u2248 ", fmt(sum(.gsa_km2[as.character(g)], na.rm = TRUE))), "from the map polygons; 01 computes the exact value")
  } else stat("Model area", "computed by 01", "these GSAs are not in the last run's model_area_cells.csv", warn = TRUE)
  uns <- intersect(g, .unsurveyed)
  fluidRow(
    stat("GSAs", length(g), paste(sort(g), collapse = ", ")),
    area_box,
    stat("Survey coverage", paste0(length(setdiff(g, .unsurveyed)), " of ", length(g)),
         if (length(uns)) paste0("GSA ", paste(uns, collapse = ", "), ": survey density assumed") else "all GSAs sampled by MEDITS",
         warn = length(uns) > 0),
    stat("Catch countries", length(unique(.gsa_state[as.character(g)])), paste(unique(.gsa_state[as.character(g)]), collapse = ", ")))
})

## --- Settings block: the exact code the Run button executes ---------------
## Paths written into R code must use "/" - on Windows a path such as
## C:\Users\... inside "..." is read as escape codes (\U) and the run fails.
.fwd <- function(p) gsub("\\\\", "/", p)
## --- Which scripts to run ---------------------------------------------------
## Tick boxes -> RUN_STEPS (1-4 = 01-04, 5 = 05 environment, 6 = 05b Ecospace maps,
## 7 = 06 diagnostics, always last). A later script reads what the earlier ones
## wrote to the output folder, so a script can run alone only if those files
## are already there (from an earlier run). What each one reads:
##   02: ecopath_ecosim_inputs.xlsx (Ecopath_B) and biomass_proportion_by_species_fg.csv, from 01
##   03: biomass_proportion_by_species_fg.csv from 01; F_by_fg.csv from 02
##   04: ecopath_ecosim_inputs.xlsx and biomass_proportion_by_species_fg.csv, from 01
##        (03's P/B, Q/B only feed the references sheet - used if present)
##   06 (step 7): ecopath_ecosim_inputs.xlsx from 01; F_by_fg.csv from 02
steps_sel <- reactive(sort(as.integer(input$steps_chk)))
steps_txt <- reactive({
  s <- steps_sel()
  if (!length(s)) "integer(0)"
  else if (length(s) == 1) as.character(s)
  else if (all(diff(s) == 1)) paste0(min(s), ":", max(s))
  else paste0("c(", paste(s, collapse = ", "), ")")
})
observeEvent(input$steps_all,    updateCheckboxGroupInput(session, "steps_chk", selected = 1:7))
observeEvent(input$steps_main,   updateCheckboxGroupInput(session, "steps_chk", selected = c(1:4, 7)))
observeEvent(input$steps_only_env, updateCheckboxGroupInput(session, "steps_chk", selected = 5:6))
observeEvent(input$steps_only_esp, updateCheckboxGroupInput(session, "steps_chk", selected = 6))
observeEvent(input$steps_none,   updateCheckboxGroupInput(session, "steps_chk", selected = character(0)))
observeEvent(input$steps_after1, updateCheckboxGroupInput(session, "steps_chk", selected = c(2:4, 7)))
observeEvent(input$steps_only_diag, updateCheckboxGroupInput(session, "steps_chk", selected = 7))
.step_needs <- list(
  `2` = list(list(1, "ecopath_ecosim_inputs.xlsx"), list(1, "biomass/biomass_proportion_by_species_fg.csv")),
  `3` = list(list(1, "biomass/biomass_proportion_by_species_fg.csv"), list(2, "fisheries/F_by_fg.csv")),
  `4` = list(list(1, "ecopath_ecosim_inputs.xlsx"), list(1, "biomass/biomass_proportion_by_species_fg.csv")),
  `7` = list(list(1, "ecopath_ecosim_inputs.xlsx"), list(2, "fisheries/F_by_fg.csv")))
.step_out <- c(`1` = "biomass", `2` = "fisheries", `3` = "pbqb-traits", `4` = "diet", `5` = "environment", `7` = "validation")
## settings lines that change results (no comments, RUN_STEPS, CLEAN_START or source())
.result_settings <- function(x) {
  x <- trimws(sub("#.*$", "", x[!grepl("^\\s*##", x)]))
  x[nzchar(x) & !grepl("^(RUN_STEPS|CLEAN_START)\\b|^source\\(", x)]
}
steps_problems <- reactive({
  s <- steps_sel()
  if (is.na(.base_out)) return(list(missing = character(0), stale = character(0), changed = character(0)))
  od <- .inputs_run_dir()   # this run's folder: the outputs of earlier runs with the same inputs
  missing <- character(0)
  for (k in s) for (nd in .step_needs[[as.character(k)]]) {
    p <- nd[[1]]; f <- nd[[2]]
    if (!(p %in% s) && !file.exists(file.path(od, f)))
      missing <- c(missing, sprintf("%s needs %s from %s, which is not in the output folder yet - tick %s too.",
                                    .step_names[k], basename(f), .step_names[p], .step_names[p]))
  }
  ## later scripts left unticked whose outputs on disk came from the old run of an earlier ticked one
  stale <- character(0)
  if (length(s)) {
    later <- setdiff(c(1:4, 7), s)   # the main scripts (not 05/05b)
    later <- later[later > min(s)]
    later <- later[dir.exists(file.path(od, .step_out[as.character(later)]))]
    if (length(later)) stale <- sprintf("The outputs of %s on disk will still come from the previous run, so they won't match the new %s.",
                                        paste(.step_names[later], collapse = ", "), .step_names[min(s)])
  }
  ## skipped earlier scripts: were their outputs made with the same settings?
  changed <- character(0)
  if (length(s) && min(s) > 1 && file.exists(.settings_file)) {
    old <- .result_settings(.settings_lines()); new <- .result_settings(config_code())
    diff_new <- setdiff(new, old)
    if (length(diff_new)) changed <- diff_new
  }
  list(missing = unique(missing), stale = stale, changed = changed)
})
output$steps_check <- renderUI({
  pr <- steps_problems()
  out <- list()
  if (length(pr$missing))
    out <- c(out, list(tags$div(class = "alert alert-danger py-1 px-2 mb-1 small", lapply(pr$missing, tags$div))))
  if (length(pr$stale))
    out <- c(out, list(tags$div(class = "alert alert-warning py-1 px-2 mb-1 small", pr$stale)))
  if (length(pr$changed))
    out <- c(out, list(tags$div(class = "alert alert-warning py-1 px-2 mb-1 small",
      tags$div(sprintf("Settings differ from the last run (%s), whose outputs the unticked earlier scripts would reuse. Changed or new:",
                       format(file.mtime(.settings_file), "%d %b %H:%M"))),
      tags$code(style = "white-space: pre-wrap; font-size: .8rem;", paste(pr$changed, collapse = "\n")),
      tags$div("Tick the earlier scripts too if those settings should apply to them."))))
  tagList(out)
})

config_code <- reactive({
  yr <- function(v) paste0(v[1], ":", v[2])
  tf <- function(x) if (isTRUE(x)) "TRUE" else "FALSE"
  common <- c(
    sprintf("YEAR_ECOPATH     <- %s   # Ecopath baseline", yr(input$ecopath_years)),
    sprintf("TS_YEARS         <- %s   # Ecosim biomass series", yr(input$ts_years)),
    sprintf("STRATA           <- %s", tf(input$strata)),
    sprintf("DROP_OUTLIERS    <- %s", tf(input$drop_outliers)),
    sprintf("USE_EXTRA_DATA   <- %s   # extra survey/assessment files in data/extra_data", tf(input$extra_data)),
    sprintf("NORMALIZE_TS     <- %s", tf(input$normalize_ts)),
    sprintf("ECOSIM_SPIKE_FILTER   <- TRUE   # Ecosim series: Ecopath haul rule on the years"),
    sprintf("ECOSIM_DROP_OUTLIERS  <- %s", tf(if (is.null(input$ecosim_drop_outliers)) TRUE else input$ecosim_drop_outliers)),
    sprintf("ECOPATH_B_FILL_MODE  <- \"%s\"   # FGs with no Ecopath-years biomass", if (isTRUE(input$fill_b)) "window_mean" else "nearest"),
    if (isTRUE(input$fill_b) && length(input$fill_years) == 2) sprintf("ECOPATH_B_FILL_YEARS <- %s", yr(input$fill_years)),
    if (!is.na(fg_path())) sprintf("FG_SPECIES_FILE  <- \"%s\"   # species -> FG table", .fwd(fg_path())),
    sprintf("APPLY_CATCHABILITY <- %s   # MEDITS catchability correction", tf(input$catch_q)),
    if (isTRUE(input$catch_q) && !is.na(catch_path())) sprintf("CATCHABILITY_FILE <- \"%s\"   # uploaded catchability table", .fwd(catch_path())),
    if (!is.na(other_survey())) sprintf("OTHER_SURVEY_FILE <- \"%s\"   # biomass from any survey: species, year, biomass_t_km2", .fwd(other_survey())),
    if (identical(input$esp_grid_mode, "file") && !is.na(ecospace_depth())) sprintf("ECOSPACE_DEPTH_FILE <- \"%s\"   # Ecospace base map (05b)", .fwd(ecospace_depth())),
    if (identical(input$esp_grid_mode, "common") && !is.null(input$esp_common_grid) && nzchar(input$esp_common_grid))
      sprintf("ECOSPACE_GRID <- \"%s\"   # common grid (grids/, 05g): Ecospace base map and drivers on the shared lattice (05b)", input$esp_common_grid),
    if (identical(input$esp_grid_mode, "cell") && is.finite(as.numeric(input$esp_cell_arcmin)))
      sprintf("ECOSPACE_CELL_SIZE <- %s/60   # Ecospace base map at %s arc-min, depth from EMODnet (05b)", input$esp_cell_arcmin, input$esp_cell_arcmin),
    if (6 %in% steps_sel() && !is.null(input$esp_step)) sprintf("ECOSPACE_DRIVER_STEP <- \"%s\"", input$esp_step),
    if (any(c(5, 6) %in% steps_sel())) sprintf("ENV_SCENARIOS    <- c(%s)   # climate scenarios of the drivers (05s, 05b; optional, none = historical only)",
                                     if (length(input$env_scen)) paste0("\"", input$env_scen, "\"", collapse = ", ") else ""),
    if (5 %in% steps_sel() && length(input$env_scen) && !is.null(input$env_scen_end)) sprintf("ENV_SCEN_END     <- %d", as.integer(input$env_scen_end)),
    if (6 %in% steps_sel() && !is.null(input$esp_scaling)) sprintf("ECOSPACE_DRIVER_SCALING <- \"%s\"", input$esp_scaling),
    if (4 %in% steps_sel()) c(
      sprintf("DIET_ENGINE <- \"%s\"   # diet sources (04)", if ("dietcalc" %in% input$diet_sources) "dietcalc" else "pipeline"),
      sprintf("DIET_FALLBACK_ENABLE_MAISHA <- %s", tf("maisha" %in% input$diet_sources)),
      sprintf("DIET_FALLBACK_ENABLE_FISHBASE <- %s", tf("fishbase" %in% input$diet_sources)),
      sprintf("DIET_FALLBACK_ENABLE_ECOBASE <- %s", tf("ecobase" %in% input$diet_sources))),
    if (4 %in% steps_sel() && "dietcalc" %in% input$diet_sources) c(
      if (!is.null(input$dietcalc_dir) && nzchar(trimws(input$dietcalc_dir))) sprintf("DIETCALC_DIR <- \"%s\"", .fwd(path.expand(trimws(input$dietcalc_dir)))),
      if (!is.null(input$dietcalc_db) && nzchar(trimws(input$dietcalc_db))) sprintf("DIETCALC_DB <- \"%s\"", .fwd(path.expand(trimws(input$dietcalc_db)))),
      if (!is.null(input$dietcalc_config) && nzchar(trimws(input$dietcalc_config))) sprintf("DIETCALC_CONFIG_DIR <- \"%s\"", .fwd(path.expand(trimws(input$dietcalc_config)))),
      if (!is.null(input$dietcalc_region)) sprintf("DIETCALC_REGION <- \"%s\"", input$dietcalc_region),
      if (!is.null(input$dietcalc_nobio)) sprintf("DIETCALC_NO_BIOMASS_PREY <- \"%s\"", input$dietcalc_nobio)),
    if (!is.null(survey_files()$TA)) sprintf("MEDITS_TA_FILE   <- \"%s\"   # own MEDITS hauls", .fwd(survey_files()$TA$path)),
    if (!is.null(survey_files()$TB)) sprintf("MEDITS_TB_FILE   <- \"%s\"   # own MEDITS catch", .fwd(survey_files()$TB$path)),
    if (!is.null(survey_files()$TC)) sprintf("MEDITS_TC_FILE   <- \"%s\"   # own MEDITS length/maturity", .fwd(survey_files()$TC$path)),
    if (!is.null(survey_files()$MEDIAS_abundance) && !is.null(survey_files()$MEDIAS_biomass))
      sprintf("MEDIAS_DIR       <- \"%s\"   # own MEDIAS abundance.csv + biomass.csv", .fwd(dirname(survey_files()$MEDIAS_biomass$path))),
    sprintf("SMALL_PELAGIC_SOURCE <- \"%s\"   # sardine/anchovy biomass: medias / medits / stock_assessment", if (is.null(input$sp_src)) "medias" else input$sp_src),
    sprintf("PHYTO_SOURCE     <- \"%s\"   # phytoplankton B and P/B: isimip / copernicus (05)", if (is.null(input$phyto_src)) "copernicus" else input$phyto_src),
    sprintf("EWE_MODEL_NAME   <- \"%s\"   # EwE import files (ewe_import/): file name start", if (is.null(input$ewe_model) || !nzchar(input$ewe_model)) "Western_Mediterranean_Sea" else input$ewe_model),
    sprintf("EWE_EXPORT_FORMAT <- \"both\"   # csv files and one xlsx"),
    sprintf("EWE_DECIMAL      <- \"%s\"   # decimal separator of the EwE csv files", if (is.null(input$ewe_dec)) "," else input$ewe_dec))
  head <- c(sprintf("## WMed-EwEbuilder settings - from WMed-EwEbuilder.qmd, %s", format(Sys.time(), "%Y-%m-%d %H:%M")),
            "## Run from the WMed-EwEbuilder/ folder of the repo (folders found by wmed_paths.R).",
            "CLEAN_START      <- FALSE   # keep the settings below")
  if (identical(input$area_mode, "custom")) {
    c(head,
      sprintf("RUN_STEPS        <- %s", steps_txt()),
      "AREA_MODE        <- \"custom\"",
      sprintf("AREA_NAME        <- \"%s\"", gsub("[^A-Za-z0-9_-]", "_", input$area_name)),
      if (identical(input$custom_type, "shapefile")) c(
        "CUSTOM_AREA_TYPE <- \"shapefile\"",
        sprintf("CUSTOM_SHAPEFILE_PATH <- \"%s\"", if (is.null(custom_shape())) "<upload the region file>" else .fwd(custom_shape()$path)))
      else c(
        "CUSTOM_AREA_TYPE <- \"bbox\"",
        sprintf("CUSTOM_BBOX      <- c(xmin = %s, xmax = %s, ymin = %s, ymax = %s)",
                input$bbox_xmin, input$bbox_xmax, input$bbox_ymin, input$bbox_ymax)),
      common,
      "## the ticked steps run for the region; catch (02) from the GSA(s) it overlaps, weighted by overlap",
      "source(\"run_pipeline_demo.R\")")
  } else {
    c(head,
      sprintf("RUN_STEPS        <- %s", steps_txt()),
      sprintf("MODEL_GSAS       <- c(%s)", paste(sort(as.numeric(input$gsas)), collapse = ", ")),
      sprintf("MODEL_AREA_BASIS <- \"%s\"", input$basis),
      common,
      "## catch / effort years (02) follow the Ecopath and Ecosim years",
      "source(\"run_pipeline_demo.R\")")
  }
})
output$config_text <- renderText(paste(config_code(), collapse = "\n"))
output$dl_config <- downloadHandler(
  filename = function() if (identical(input$area_mode, "custom")) "wmed_custom_settings.R" else "wmed_pipeline_settings.R",
  content = function(file) writeLines(config_code(), file))

## --- Run -------------------------------------------------------------------
run_state <- reactiveVal("idle")          # idle | running | done | error
run_started <- reactiveVal(NULL)
run_finished <- reactiveVal(NULL)
run_steps <- reactiveVal(c(1:4, 7))
step_seen <- reactiveVal(list())          # step number -> time its start line was first seen
last_finished <- reactiveVal(Sys.time())  # changes after every run -> images reload
run_note <- reactiveVal("")

.pid_alive <- function() {
  pid <- if (file.exists(.pid_file)) suppressWarnings(as.integer(readLines(.pid_file, warn = FALSE)[1])) else NA
  if (is.na(pid)) return(FALSE)
  if (.Platform$OS.type == "windows") {   # pskill(pid, 0) does not test a process on Windows
    out <- tryCatch(suppressWarnings(system2("tasklist", c("/FI", shQuote(paste("PID eq", pid)), "/NH", "/FO", "CSV"),
                                             stdout = TRUE, stderr = FALSE)), error = function(e) character(0))
    return(any(grepl(sprintf('"%d"', pid), out, fixed = TRUE)))
  }
  isTRUE(tryCatch(tools::pskill(pid, 0L), error = function(e) FALSE))
}
## Text read from the run's files is made valid UTF-8 before it is shown:
## a Windows message in the run's console (e.g. the Microsoft Store
## "Python not found" text, in the system code page) is not UTF-8, and
## one such line closed the page's connection ("Could not decode a text
## frame as UTF-8") - the page went grey (2026-10-27).
.utf8 <- function(x) {
  bad <- !is.na(x) & !validUTF8(x)
  if (any(bad)) x[bad] <- iconv(x[bad], "CP1252", "UTF-8", sub = "?")
  bad <- !is.na(x) & !validUTF8(x)
  if (any(bad)) x[bad] <- iconv(x[bad], "UTF-8", "UTF-8", sub = "?")
  x
}
.settings_lines <- function() if (file.exists(.settings_file)) readLines(.settings_file, warn = FALSE) else character(0)

## Minutes each script took, per run (run = start time of the run)
.times_file <- file.path(.run_dir, "step_times_v2.csv")   # v2: steps renumbered 2026-11 (5 = environment, 7 = diagnostics)
.step_done_min <- function() {   # minutes of the scripts done so far in this run, named by step
  l <- if (file.exists(.progress_file)) readLines(.progress_file, warn = FALSE) else character(0)
  l <- grep("^--- Step \\d/\\d done in [0-9.]+ min", l, value = TRUE)
  setNames(as.numeric(sub("^--- Step \\d/\\d done in ([0-9.]+) min.*", "\\1", l)), sub("^--- Step (\\d)/\\d.*", "\\1", l))
}
.record_step_times <- function() {
  m <- .step_done_min(); if (!length(m) || !file.exists(.settings_file)) return(invisible())
  run <- format(file.mtime(.settings_file), "%Y-%m-%d %H:%M:%S")
  old <- if (!file.exists(.times_file)) NULL else tryCatch(utils::read.csv(.times_file, stringsAsFactors = FALSE), error = function(e) NULL)
  if (!is.null(old) && run %in% old$run) return(invisible())
  new <- data.frame(run = run, step = as.integer(names(m)), minutes = unname(m))
  if (.scen_in_settings()) new$step[new$step == 5] <- 8L   # 05 with scenarios timed apart
  tryCatch(utils::write.csv(rbind(old, new), .times_file, row.names = FALSE), error = function(e) NULL)
}
.step_min_now <- function(scen = FALSE) {
  d <- .step_min_default
  h <- if (!file.exists(.times_file)) NULL else tryCatch(utils::read.csv(.times_file, stringsAsFactors = FALSE), error = function(e) NULL)
  if (!is.null(h) && nrow(h)) for (k in seq_along(d)) {
    x <- utils::tail(h$minutes[h$step == k & is.finite(h$minutes)], 5)
    if (length(x)) d[k] <- stats::median(x)
  }
  d[!is.finite(d)] <- 2   # a script with no timing yet
  if (isTRUE(scen)) d[5] <- d[8]
  d[1:7]
}

## Reopened page: pick up the last run started from here (finished, failed,
## or still going)
if (file.exists(.settings_file)) {
  run_started(file.mtime(.settings_file))
  .st <- grep("^RUN_STEPS", .settings_lines(), value = TRUE)
  run_steps(tryCatch(eval(parse(text = sub("^[^<]*<-", "", .st[1]))), error = function(e) c(1:4, 7)))
  if (file.exists(.status_file)) {
    run_state(if (identical(readLines(.status_file, warn = FALSE)[1], "done")) "done" else "error")
    run_finished(file.mtime(.status_file))
    if (identical(isolate(run_state()), "done")) .record_step_times()   # a run that ended while the page was closed (isolate: no reactive context here)
  } else if (.pid_alive()) {
    run_state("running")
  } else {
    run_state("error"); run_finished(file.mtime(.console))
    run_note("The last run from this page stopped without finishing (R or RStudio was closed?).")
  }
}

observe({   # Run button label; disabled while running or with no shapefile (disabled= needs shiny >= 1.11)
  custom <- identical(input$area_mode, "custom")
  no_shape <- custom && identical(input$custom_type, "shapefile") && is.null(custom_shape())
  lab <- if (identical(run_state(), "running")) "Running..." else if (custom) "Run pipeline for this region" else "Run pipeline"
  if (utils::packageVersion("shiny") >= "1.11.0")
    updateActionButton(session, "run", label = lab, disabled = no_shape || identical(run_state(), "running")) else
    updateActionButton(session, "run", label = lab)
})

## Stop: ends the run's R process and everything it started (e.g. a
## copernicusmarine download), after a confirmation. Outputs of scripts
## that already finished stay; the script that was running is incomplete.
observe({
  if (utils::packageVersion("shiny") >= "1.11.0")
    updateActionButton(session, "stop", disabled = !identical(run_state(), "running"))
})
observeEvent(input$stop, {
  if (!identical(run_state(), "running")) { showNotification("No run is going.", duration = 4); return() }
  showModal(modalDialog(title = "Stop the run?",
    "The script that is running now stops halfway; scripts that already finished keep their outputs.",
    footer = tagList(modalButton("Cancel"), actionButton("stop_yes", "Stop the run", class = "btn-danger"))))
})
.stopped_by_user <- function() file.exists(.status_file) && isTRUE(grepl("stopped by the user", readLines(.status_file, warn = FALSE)[1]))
observeEvent(input$stop_yes, {
  removeModal()
  pid <- if (file.exists(.pid_file)) suppressWarnings(as.integer(readLines(.pid_file, warn = FALSE)[1])) else NA
  if (!is.na(pid)) {
    if (.Platform$OS.type == "windows") {
      ## /T also ends the processes the run started (Rscript children, copernicusmarine)
      suppressWarnings(system2("taskkill", c("/PID", pid, "/T", "/F"), stdout = FALSE, stderr = FALSE))
    } else {
      suppressWarnings(system2("pkill", c("-TERM", "-P", pid), stdout = FALSE, stderr = FALSE))
      tools::pskill(pid)
    }
  }
  writeLines("error: stopped by the user", .status_file)
  run_state("error"); run_finished(Sys.time()); last_finished(Sys.time())
  run_note("Stopped by the user - outputs of the scripts that had finished are kept.")
  showNotification("Run stopped.", type = "warning", duration = 6)
})

observeEvent(input$run, {
  custom <- identical(input$area_mode, "custom")
  if (identical(run_state(), "running")) return()
  if (custom && identical(input$custom_type, "shapefile") && is.null(custom_shape())) {
    showNotification("Upload the region file first.", type = "error"); return() }
  if (!custom && !length(input$gsas)) { showNotification("Select at least one GSA.", type = "error"); return() }
  if (!length(steps_sel())) { showNotification("Tick at least one script to run.", type = "error"); return() }
  .chk <- steps_problems()
  if (length(.chk$missing)) {
    showNotification(paste(c("Can't start:", .chk$missing), collapse = " "), type = "error", duration = 15); return() }
  ## Setup not checked or local data not updated in this session: ask first
  if (!isTRUE(.pre_done$setup) || !isTRUE(.pre_done$sync)) { .pre_run_modal(); return() }
  .run_after_checks()
})
## the last checks before starting (also after the pre-run window)
.run_after_checks <- function() {
  ## 05 needs a Copernicus Marine login: ask for it first if this laptop has none
  if (5 %in% steps_sel() && !.cm_has_login()) { .cm_login_modal(then_run = TRUE); return() }
  .start_run()
}

## --- Before a run: Check setup and Update local data -----------------------
## A window when Run is pressed and, in this session, the setup was not
## checked (card 0, Check setup) or the local copy of the data was not
## updated from the shared folder (card 0, Update local data). Both can be
## done from the window; "Run anyway" starts without them.
.pre_done <- reactiveValues(setup = FALSE, sync = FALSE, setup_ok = NA, sync_msg = "")
.pre_run_modal <- function() {
  showModal(modalDialog(
    title = "Before running",
    tags$p("Two checks are recommended before each run. Tick them off here, or run anyway."),
    uiOutput("pre_status"),
    footer = tagList(
      actionButton("pre_check", "Check setup", icon = icon("stethoscope"), class = "btn-outline-secondary"),
      actionButton("pre_sync", if (isTRUE(.paths$using_local_copy)) "Update local data" else "Make local copy of the data",
                   icon = icon("rotate"), class = "btn-outline-secondary"),
      actionButton("pre_run", "Run", icon = icon("play"), class = "btn-primary"),
      modalButton("Cancel")),
    size = "l", easyClose = FALSE))
}
output$pre_status <- renderUI({
  item <- function(done, label, detail) tags$div(class = "mb-2",
    tags$span(style = "font-size:1.1em", if (done) "\u2705 " else "\u2B1C "), tags$strong(label), tags$div(class = "wm-help ms-4", detail))
  rep <- NULL
  if (isTRUE(.pre_done$setup)) {
    x <- .setup_items(); bad <- x[!x$ok, , drop = FALSE]
    rep <- if (nrow(bad)) tags$div(class = "ms-4 text-danger small", lapply(seq_len(nrow(bad)), function(i) tags$div("\u274C ", tags$strong(bad$item[i]), ": ", bad$fix[i])))
           else tags$div(class = "ms-4 text-success small", "Everything needed was found.")
  }
  tagList(
    item(isTRUE(.pre_done$setup), "Setup checked", "Folders, FG table, packages, internet and the Copernicus login (card 0, Check setup)."), rep,
    item(isTRUE(.pre_done$sync), "Local data up to date", if (nzchar(.pre_done$sync_msg)) .pre_done$sync_msg else
      "Copies the new or changed files of the shared pCloud folder to the local copy the run reads (card 0, Update local data)."))
})
observeEvent(input$pre_check, { .pre_done$setup <- TRUE })
observeEvent(input$pre_sync, { r <- .do_sync_local(); if (!is.null(r)) .pre_done$sync_msg <- r })
observeEvent(input$pre_run, { removeModal(); .run_after_checks() })

## Starts the run (Run button, or after the Copernicus login window)
.start_run <- function() {
  custom <- identical(isolate(input$area_mode), "custom")
  unlink(c(.status_file, .progress_file, .console, .pid_file))
  writeLines(isolate(config_code()), .settings_file)
  Sys.setenv(WMED_PROGRESS_FILE = .progress_file)   # inherited by the Rscript process
  ## The settings block, with the final source() wrapped so the result is reported back here
  body <- isolate(config_code())
  body <- body[!grepl("^##", body)]
  body <- sub("^source\\(\"01_biomass.R\"\\).*$", paste0(
    "res <- tryCatch({ cat('--- Step 1/5: 01_biomass.R\\n', file = Sys.getenv('WMED_PROGRESS_FILE'), append = TRUE); ",
    "source('01_biomass.R'); cat('--- Step 1/5 done\\n', file = Sys.getenv('WMED_PROGRESS_FILE'), append = TRUE); 'done' }, ",
    "error = function(e) paste('error:', conditionMessage(e)))"), body)
  ## Windows: the run writes its own console.txt through an R connection.
  ## With system2(stdout = file) Windows keeps that file locked while the
  ## run goes, so this page could not read it ("cannot open the
  ## connection") and the box stayed empty. Every message is flushed at
  ## once so the box is live; system2's own output (R start-up errors
  ## only) goes to console_raw.txt.
  win_head <- if (.Platform$OS.type == "windows") c(
    sprintf(".wm_con <- file('%s', open = 'wt')", .fwd(.console)),
    "sink(.wm_con); sink(.wm_con, type = 'message')",
    "globalCallingHandlers(message = function(m) { cat(conditionMessage(m), file = .wm_con); flush(.wm_con); invokeRestart('muffleMessage') })")
  win_tail <- if (.Platform$OS.type == "windows") "flush(.wm_con); sink(type = 'message'); sink(); close(.wm_con)"
  code <- paste(c(sprintf("writeLines(as.character(Sys.getpid()), '%s')", .fwd(.pid_file)), win_head, sub("^source\\(\"run_pipeline_demo.R\"\\)$",
                      "res <- tryCatch({ source('run_pipeline_demo.R'); 'done' }, error = function(e) paste('error:', conditionMessage(e)))", body),
                  win_tail, sprintf("writeLines(res, '%s')", .fwd(.status_file))), collapse = "\n")
  old <- setwd(file.path(.git_dir, "WMed-EwEbuilder")); on.exit(setwd(old))
  ## The run's code goes in a file: on Windows a multi-line "Rscript -e" does
  ## not survive the command line (cmd.exe), so the run never started there.
  .run_script <- file.path(.run_dir, "run.R")
  writeLines(code, .run_script)
  .out_file <- if (.Platform$OS.type == "windows") file.path(.run_dir, "console_raw.txt") else .console
  system2(file.path(R.home("bin"), "Rscript"), shQuote(.fwd(.run_script)), wait = FALSE, stdout = .out_file, stderr = .out_file)
  run_state("running"); run_started(Sys.time()); run_finished(NULL); run_note(""); step_seen(list())
  run_target(isolate(.inputs_run_dir()))
  run_steps(isolate(.with_auto05(steps_sel(), input$phyto_src)))
  showNotification(paste0("Pipeline started - outputs in ", .run_label(isolate(run_target())), ". Progress is shown below the button."), duration = 8)
}

## --- Copernicus Marine login (needed by 05 environment) -------------------
## Each user types their own account once in a window on the page. It is
## saved in that user's own .Renviron (as COPERNICUSMARINE_SERVICE_USERNAME
## / _PASSWORD, read by lib_cmems_phytoplankton_biomass.R) and set for this
## R session, so the run started from here inherits it. It never goes into
## the settings block, the run's script or the logs.
.renviron_candidates <- function() {
  up <- Sys.getenv("USERPROFILE")
  unique(c(path.expand("~/.Renviron"), if (nzchar(up)) file.path(up, c(".Renviron", "Documents/.Renviron"))))
}
.cm_has_login <- function() {
  if (!nzchar(Sys.getenv("COPERNICUSMARINE_SERVICE_USERNAME")))
    for (f in .renviron_candidates()) if (file.exists(f)) try(readRenviron(f), silent = TRUE)
  if (nzchar(Sys.getenv("COPERNICUSMARINE_SERVICE_USERNAME")) && nzchar(Sys.getenv("COPERNICUSMARINE_SERVICE_PASSWORD"))) return(TRUE)
  up <- Sys.getenv("USERPROFILE")
  any(file.exists(unique(c(path.expand("~/.copernicusmarine/.copernicusmarine-credentials"),
                           if (nzchar(up)) file.path(up, ".copernicusmarine", ".copernicusmarine-credentials")))))
}
cm_then_run <- reactiveVal(FALSE)
.cm_login_modal <- function(then_run = FALSE) {
  cm_then_run(then_run)
  showModal(modalDialog(title = "Copernicus Marine login",
    tags$p("05 environment downloads data from the Copernicus Marine Service, which needs your own free account (",
           tags$a("register here", href = "https://data.marine.copernicus.eu/register", target = "_blank"), ")."),
    textInput("cm_user", "Username", value = Sys.getenv("COPERNICUSMARINE_SERVICE_USERNAME")),
    passwordInput("cm_pass", "Password"),
    tags$small(class = "text-muted", "Saved only on this computer, in your own .Renviron file; never in the code, the settings or the logs."),
    footer = tagList(modalButton("Cancel"), actionButton("cm_save", if (then_run) "Save and run" else "Save", class = "btn-primary"))))
}
observeEvent(input$cm_login_link, .cm_login_modal(then_run = FALSE))
observeEvent(input$cm_save, {
  u <- trimws(input$cm_user); p <- input$cm_pass
  if (!nzchar(u) || !nzchar(p)) { showNotification("Type the username and the password.", type = "error"); return() }
  Sys.setenv(COPERNICUSMARINE_SERVICE_USERNAME = u, COPERNICUSMARINE_SERVICE_PASSWORD = p)
  f <- path.expand("~/.Renviron")
  ok <- tryCatch({
    old <- if (file.exists(f)) readLines(f, warn = FALSE) else character(0)
    old <- old[!grepl("^COPERNICUSMARINE_SERVICE_(USERNAME|PASSWORD)=", old)]
    writeLines(c(old, paste0("COPERNICUSMARINE_SERVICE_USERNAME=", u), paste0("COPERNICUSMARINE_SERVICE_PASSWORD=", p)), f)
    Sys.chmod(f, mode = "0600"); TRUE
  }, error = function(e) FALSE)
  removeModal()
  showNotification(if (ok) "Copernicus login saved." else "Login set for this session only (could not write .Renviron).",
                   type = if (ok) "message" else "warning", duration = 6)
  if (isTRUE(cm_then_run())) { cm_then_run(FALSE); .start_run() }
})

## Poll the status file while a run is going
observe({
  if (!identical(run_state(), "running")) return()
  invalidateLater(5000)
  if (file.exists(.status_file)) {
    res <- readLines(.status_file, warn = FALSE)[1]
    run_state(if (identical(res, "done")) "done" else "error")
    run_finished(file.mtime(.status_file))
    if (!is.null(run_target()) && dir.exists(run_target())) .results_dir(run_target())   # show this run's results
    last_finished(Sys.time())
    if (identical(res, "done")) .record_step_times()
    showNotification(if (identical(res, "done")) "Pipeline finished - plots updated." else res,
                     type = if (identical(res, "done")) "message" else "error", duration = NULL)
  } else if (file.exists(.pid_file) && !.pid_alive()) {
    run_state("error"); run_finished(Sys.time()); last_finished(Sys.time())
    run_note("The run stopped without finishing - see the last lines below.")
  }
})

## Progress: read the "--- Step i/7: ..." / "--- Step i/7 done in x min ---"
## lines that run_pipeline_demo.R writes, and estimate the share done from
## the expected minutes per script.
## Floating run status (bottom right of the page)
output$run_pill <- renderUI({
  st <- run_state()
  if (identical(st, "running")) invalidateLater(3000)
  if (identical(st, "idle"))
    return(tags$a(class = "wm-pill wm-pill-idle", href = "#", `data-target` = "wm-card-6", title = "Go to the Run card (card 6)",
                  icon("play"), "Run pipeline"))
  if (identical(st, "running")) {
    lines <- if (file.exists(.progress_file)) readLines(.progress_file, warn = FALSE) else character(0)
    started <- as.integer(sub("^--- Step (\\d)/\\d:.*", "\\1", grep("^--- Step \\d/\\d: ", lines, value = TRUE)))
    finished <- as.integer(sub("^--- Step (\\d)/\\d done.*", "\\1", grep("^--- Step \\d/\\d done", lines, value = TRUE)))
    cur <- setdiff(started, finished); cur <- if (length(cur)) max(cur) else NA
    el <- if (is.null(run_started())) NA else as.numeric(difftime(Sys.time(), run_started(), units = "mins"))
    return(tags$a(class = "wm-pill wm-pill-running", href = "#", `data-target` = "wm-card-6", title = "Go to the Run card",
                  tags$span(class = "spinner-border", role = "status"),
                  paste0("Running", if (!is.na(cur)) paste0(" step ", cur, "/7: ", .step_names[cur]) else "",
                         if (is.finite(el)) sprintf(" \u00b7 %.0f min", el) else "")))
  }
  if (identical(st, "done"))
    return(tags$a(class = "wm-pill wm-pill-done", href = "#", `data-target` = "wm-card-7", title = "Go to the Results",
                  icon("check"), "Run finished \u00b7 see Results"))
  tags$a(class = "wm-pill wm-pill-error", href = "#", `data-target` = "wm-card-6", title = "Go to the Run card",
         icon("triangle-exclamation"), "Run stopped \u00b7 see Run")
})

output$run_progress <- renderUI({
  invalidateLater(3000)
  st <- run_state()
  if (identical(st, "idle")) {
    steps <- .with_auto05(steps_sel(), input$phyto_src)
    if (!length(steps)) return(tags$small(class = "text-danger", "Tick at least one script."))
    sm <- .step_min_now(length(input$env_scen) > 0 && 5 %in% steps)
    return(tags$small(class = "text-muted", sprintf("Expected run time about %.0f min (%s; from the last runs on this laptop).",
                                                   sum(sm[steps]), paste(sprintf("%s %.0f", .step_names[steps], sm[steps]), collapse = ", "))))
  }
  lines <- if (file.exists(.progress_file)) readLines(.progress_file, warn = FALSE) else character(0)
  started <- as.integer(sub("^--- Step (\\d)/\\d:.*", "\\1", grep("^--- Step \\d/\\d: ", lines, value = TRUE)))
  finished <- as.integer(sub("^--- Step (\\d)/\\d done.*", "\\1", grep("^--- Step \\d/\\d done", lines, value = TRUE)))
  seen <- isolate(step_seen())
  for (k in setdiff(started, as.integer(names(seen)))) seen[[as.character(k)]] <- Sys.time()
  isolate(step_seen(seen))
  ## time left = expected minutes of the scripts not started yet + what is
  ## left of the expected time of the running one (at least 5 % of it)
  sm <- .step_min_now(.scen_in_settings()); took <- .step_done_min()
  steps <- unique(c(started, run_steps()))   # in the order they run (05 first when the phytoplankton needs it)
  current <- setdiff(started, finished); current <- if (length(current)) max(current) else NA
  done_min <- sum(took[as.character(intersect(finished, steps))], na.rm = TRUE)
  cur_min <- if (!is.na(current)) as.numeric(difftime(Sys.time(), seen[[as.character(current)]], units = "mins")) else 0
  left_min <- sum(sm[setdiff(steps, c(finished, current))]) +
              (if (!is.na(current)) max(sm[current] - cur_min, 0.05 * sm[current]) else 0)
  pct <- if (st == "done") 100 else if (st == "error") round(100 * done_min / max(done_min + left_min, 1e-9)) else round(100 * (done_min + cur_min) / (done_min + cur_min + left_min))
  elapsed <- as.numeric(difftime(if (is.null(run_finished())) Sys.time() else run_finished(), run_started(), units = "mins"))
  label <- switch(st,
    running = paste0(if (!is.na(current)) paste0("Running ", .step_names[current]) else "Starting",
                     " - ", length(intersect(finished, steps)), " of ", length(steps), " script(s) done - ",
                     sprintf("%.1f", elapsed), " min elapsed, about ", sprintf("%.0f", left_min), " min left",
                     if (!is.na(current) && cur_min > sm[current] * 1.2) paste0(" (", .step_names[current], " is taking longer than in the last runs",
                       if (current == 5) ": downloads of new years or the climate scenarios" else "", ")") else ""),
    done = sprintf("Finished %s, in %.1f min", format(run_finished(), "%d %b %H:%M"), elapsed),
    error = if (.stopped_by_user()) "Stopped with the Stop button" else "Stopped with an error - see below")
  colour <- switch(st, running = "bg-info", done = "bg-success", error = "bg-danger")
  ## one chip per script: done / running / waiting
  chips <- lapply(steps, function(k) {
    cls <- if (k %in% finished || st == "done") "bg-success"
           else if (identical(k, current)) (if (st == "error") "bg-danger" else "bg-info")
           else "bg-light text-dark"
    tags$span(class = paste("badge rounded-pill me-1 mb-1", cls), style = "font-size: .95rem; padding: .45em .8em;", .step_names[k])
  })
  tagList(
    tags$div(style = "font-size: 1.15rem; font-weight: 600; margin-bottom: .35rem;",
             switch(st, running = if (!is.na(current)) paste0("Step ", current, "/7: ", .step_names[current]) else "Starting...",
                    done = "Finished", error = if (.stopped_by_user()) "Stopped" else "Stopped with an error")),
    tags$div(class = "progress mb-2", style = "height: 34px; border-radius: 17px; font-size: 1.05rem;",
             tags$div(class = paste("progress-bar progress-bar-striped", colour, if (st == "running") "progress-bar-animated"),
                      role = "progressbar", style = paste0("width: ", pct, "%; font-weight: 600;"), paste0(pct, "%"))),
    tags$div(class = "mb-2", chips),
    tags$div(style = "font-size: 1rem;", label))
})

output$run_status <- renderText({
  invalidateLater(5000)
  st <- run_state()
  .tail30 <- function(f) if (file.exists(f)) tryCatch(paste(.utf8(tail(readLines(f, warn = FALSE), 30)), collapse = "\n"),
                                                    error = function(e) "") else ""
  tail_txt <- .tail30(.console)
  tail_txt <- gsub(normalizePath(path.expand("~"), winslash = "/", mustWork = FALSE), "~", gsub("\\\\", "/", tail_txt), fixed = TRUE)   # no user name on screen
  ## Windows: R start-up errors land in console_raw.txt (see the Run button)
  if (!nzchar(tail_txt) && st == "error") tail_txt <- .tail30(file.path(.run_dir, "console_raw.txt"))
  paste0("Status: ", st, "\nOutput folder: ", .show_path(.out_dir),
         if (st == "error" && file.exists(.status_file)) paste0("\n", .utf8(readLines(.status_file, warn = FALSE)[1])) else "",
         if (nzchar(run_note())) paste0("\n", run_note()) else "",
         if (nzchar(tail_txt)) paste0("\n--- last lines ---\n", tail_txt) else "")
})

## --- Files under out_dir for the figures in the text ------------------------
.ctype <- c(png = "image/png", csv = "text/csv", pdf = "application/pdf", txt = "text/plain",
            xlsx = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet")
.file_url <- session$registerDataObj("wmfile", .base_out, function(data, req) {
  q <- shiny::parseQueryString(req$QUERY_STRING)
  data <- .out_dir                                  # the results folder shown now
  root <- normalizePath(data, mustWork = FALSE)
  f <- normalizePath(file.path(data, if (is.null(q$f)) "" else q$f), mustWork = FALSE)
  ext <- tolower(tools::file_ext(f))
  if (is.null(q$f) || !startsWith(f, root) || !file.exists(f) || dir.exists(f) || !ext %in% names(.ctype))
    return(list(status = 404L, headers = list("Content-Type" = "text/plain"), body = "not found"))
  list(status = 200L, headers = list("Content-Type" = .ctype[[ext]]), body = readBin(f, "raw", file.info(f)$size))
})
## Images kept in the repo (top folder and docs/): the workflow figure
.repo_url <- session$registerDataObj("wmrepo", .git_dir, function(data, req) {
  q <- shiny::parseQueryString(req$QUERY_STRING)
  root <- normalizePath(data, mustWork = FALSE)
  f <- normalizePath(file.path(data, if (is.null(q$f)) "" else q$f), mustWork = FALSE)
  ext <- tolower(tools::file_ext(f))
  types <- c(jpg = "image/jpeg", jpeg = "image/jpeg", png = "image/png", svg = "image/svg+xml")
  if (is.null(q$f) || !startsWith(f, root) || !file.exists(f) || !ext %in% names(types))
    return(list(status = 404L, headers = list("Content-Type" = "text/plain"), body = "not found"))
  list(status = 200L, headers = list("Content-Type" = types[[ext]]), body = readBin(f, "raw", file.info(f)$size))
})
observe({   # tell the page where to load the figures from; again after every run
  last_finished()
  session$sendCustomMessage("wmfile-base", list(base = .file_url, repo = .repo_url, v = as.integer(Sys.time())))
})

## --- Folders on this computer -------------------------------------------------
output$folders <- renderUI({
  row <- function(label, path, from, ok)
    tags$tr(tags$td(if (ok) "\u2705" else "\u274C"), tags$td(tags$strong(label)),
            tags$td(tags$code(if (is.na(path)) "not found" else .show_path(path))), tags$td(class = "text-muted", if (!is.na(from)) from))
  tagList(
    tags$table(class = "table table-sm mb-2", style = "font-size:.85rem;",
      row("Repo (git_dir)", .paths$git_dir, "this page's folder", dir.exists(file.path(.paths$git_dir, "WMed-EwEbuilder"))),
      row("Shared data (pCloud, read-only)", .paths$shared_dir, "copied from, never read by the run", !is.na(.paths$shared_dir) || isTRUE(.paths$using_local_copy)),
      row("Data used by the run (pcloud_dir)", .paths$pcloud_dir, .paths$pcloud_from, isTRUE(.paths$using_local_copy) || isTRUE(.paths$use_shared)),
      row("Outputs (out_dir)", .paths$out_dir, .paths$out_from, dir.exists(.paths$out_dir))),
    tags$div(class = "d-flex align-items-center gap-2 mb-2",
      actionButton("sync_local", if (isTRUE(.paths$using_local_copy)) "Update local data" else "Make local copy of the data",
                   class = "btn-sm btn-outline-primary", icon = icon("download")),
      tags$small(class = "text-muted", if (isTRUE(.paths$using_local_copy)) {
        inf <- file.path(.paths$local_data_dir, "LOCAL_COPY_INFO.txt")
        paste0("The run reads the local copy ", if (file.exists(inf)) paste0("(", sub("^synced: ", "last ", grep("^synced", readLines(inf), value = TRUE)[1]), ")") else "",
               ". Update it after the shared data change; only new or changed files are copied.")
      } else "No local copy yet: the first run makes it (~2.5 GB), or click here. The pCloud folder is then never read or written by a run.")),
    if (is.na(.paths$pcloud_dir)) tags$div(class = "alert alert-danger py-2 small",
      "The pCloud folder '", .wmed_pcloud_name, "' was not found on this computer. Is pCloud Drive running? ",
      "Otherwise paste its path below and save."),
    tags$details(open = if (is.na(.paths$pcloud_dir)) NA else NULL,
      tags$summary(class = "small text-muted", "Change the folders for this computer"),
      fluidRow(
        column(5, textInput("set_pcloud", "pCloud folder", value = if (is.na(.paths$pcloud_dir)) "" else .show_path(.paths$pcloud_dir), width = "100%")),
        column(5, textInput("set_out", "Output folder", value = .show_path(.paths$out_dir), width = "100%")),
        column(2, tags$label(HTML("&nbsp;")), actionButton("save_folders", "Save", class = "btn-outline-primary w-100"))),
      tags$div(class = "wm-help", "Saved in config.local.R in the repo, for this computer only (not committed). Reopen the page after saving.")))
})
observeEvent(input$sync_local, { .do_sync_local() })
## copies new or changed files of the shared folder to the local copy;
## returns the summary line (NULL when it failed)
.do_sync_local <- function() {
  if (is.na(.paths$shared_dir) || !dir.exists(.paths$shared_dir)) {
    showNotification("Shared (pCloud) folder not found - start pCloud Drive, then try again.", type = "error"); return(NULL) }
  id <- showNotification("Copying new or changed files from the shared folder ...", duration = NULL, type = "message")
  res <- tryCatch(withProgress(message = "Local data copy", value = 0,
                    wmed_sync_local_data(.paths$shared_dir, .paths$local_data_dir,
                                         progress = function(k, n, f) setProgress(k / n, detail = sprintf("%d / %d files", k, n)))),
                  error = function(e) e)
  removeNotification(id)
  if (inherits(res, "error")) { showNotification(paste("Copy failed:", conditionMessage(res)), type = "error", duration = NULL); return(NULL) }
  msg <- sprintf("Local copy up to date: %d new, %d updated, %d unchanged files (%s MB copied).%s",
                 res$new, res$updated, res$unchanged, res$MB_copied,
                 if (!isTRUE(.paths$using_local_copy)) " Refresh the page (reload in the browser) so it uses the copy." else "")
  showNotification(msg, duration = NULL)
  .pre_done$sync <- TRUE
  msg
}
observeEvent(input$save_folders, {
  pc <- path.expand(trimws(input$set_pcloud)); od <- path.expand(trimws(input$set_out))
  if (!dir.exists(pc)) { showNotification(paste("Folder not found:", pc), type = "error"); return() }
  if (!dir.exists(od) && !dir.create(od, recursive = TRUE, showWarnings = FALSE)) {
    showNotification(paste("Cannot create:", od), type = "error"); return() }
  f <- wmed_save_local_config(.git_dir, out_dir = od, pcloud_dir = pc)
  showNotification(paste("Saved to", f, "- stop the page and open it again (Run Document)."), duration = NULL)
})

## --- Downloads: the output files of the last run ----------------------------
makeActiveBinding(".wb_path", function() if (!is.na(.out_dir)) file.path(.out_dir, "ecopath_ecosim_inputs.xlsx") else NA_character_, environment())
makeActiveBinding(".diet_path", function() if (!is.na(.out_dir)) file.path(.out_dir, "diet", "diet_matrix_main_vs_reference.xlsx") else NA_character_, environment())
.out_tables <- function(pattern) {   # csv/xlsx under out_dir (not the plots or the page's run files)
  if (is.na(.out_dir)) return(character(0))
  f <- list.files(.out_dir, "\\.(csv|xlsx)$", recursive = TRUE)
  f <- f[!grepl("^(plots|plots_old|\\.qmd_run|isimip3a_cache|shapefiles|GFCM_GSA_shp|runs|previous_runs)", f)]
  f[grepl(pattern, f)]
}
.send_file <- function(path) function(file) {
  if (is.function(path)) path <- path()   # the file of the results folder shown when the button is clicked
  if (!file.exists(path)) stop("Not found: ", path, " - run the pipeline first.")
  file.copy(path, file)
}
.send_zip <- function(pattern) function(file) {
  f <- .out_tables(pattern)
  if (!length(f)) stop("No tables found in ", .out_dir, " - run the pipeline first.")
  old <- setwd(.out_dir); on.exit(setwd(old))
  if (requireNamespace("zip", quietly = TRUE)) zip::zip(file, f) else utils::zip(file, f, flags = "-q")
}
.stamp <- function() format(Sys.time(), "%Y%m%d")
## Fisheries management measures (data/management_measures/: tables, polygons and, once made,
## the closure maps on the common grids, e.g. for Ecospace MPAs): all files of the folder in one zip
## --- Ecopath inputs explorer: checks of the workbook (DiagnosEwE/lib_ecopath_checks.R; the full diagnostics are in DiagnosEwE) ---
source(file.path(.git_dir, "DiagnosEwE", "lib_ecopath_checks.R"), local = TRUE)
.ec_checks <- reactive({ run_state(); x <- ecopath_read_inputs(.wb_path); if (is.null(x)) return(NULL); ecopath_input_checks(x) })
output$ec_summary <- renderUI({
  ch <- .ec_checks(); if (is.null(ch)) return(tags$div(class = "wm-help", "No workbook yet: run the pipeline first."))
  cs <- if ("EE_cause" %in% names(ch)) sub(":.*", "", ch$EE_cause[!is.na(ch$EE_cause)]) else character()
  tags$p(class = "mb-1", sprintf("%d FGs: %d with an error, %d with a warning. EE above 1 in %d of %d groups with B and P/B: %d from predation, %d from catch, %d from both (column EE_cause; what_to_check says where to look).",
    nrow(ch), sum(ch$severity == "error"), sum(ch$severity == "warn"), sum(ch$EE > 1, na.rm = TRUE), sum(is.finite(ch$EE)),
    sum(cs == "predation"), sum(cs == "catch"), sum(cs == "both")))
})
output$ec_table <- DT::renderDT({
  ch <- .ec_checks(); req(ch)
  if (isTRUE(input$ec_flagged)) ch <- ch[severity != "ok"]
  ch <- ch[order(match(severity, c("error", "warn", "ok")), -EE)]          # errors first, largest EE first
  num <- c("TL", "B", "PB", "QB", "PQ", "EE_input", "U", "landings", "discards", "catch", "F", "M2", "EE", "EE_pred", "EE_fish", "RA", "RB", "diet_sum", "cannibalism")
  lead <- c("num", "name", "severity", "EE", "EE_cause", "what_to_check", "EE_pred", "EE_fish", "flags", "TL", "B", "PB", "QB", "PQ")
  ch <- ch[, c(intersect(lead, names(ch)), setdiff(names(ch), lead)), with = FALSE]
  txt <- match(intersect(c("flags", "main_predators", "EE_cause", "what_to_check"), names(ch)), names(ch)) - 1L
  DT::datatable(ch, rownames = FALSE, class = "compact hover",
                options = list(pageLength = 25, dom = '<"mb-1"f>t<"d-flex justify-content-between align-items-center mt-1"ip>',
                               columnDefs = list(list(targets = txt, width = "300px", className = "wm-wrap"),
                                                 list(targets = setdiff(seq_along(ch) - 1L, txt), className = "dt-nowrap")))) |>
    DT::formatSignif(intersect(num, names(ch)), 3) |>
    DT::formatStyle("severity", target = "row", backgroundColor = DT::styleEqual(c("error", "warn"), c("#fbd5d2", "#ffefc7"))) |>
    DT::formatStyle("severity", fontWeight = "bold", color = DT::styleEqual(c("error", "warn"), c("#9b1c12", "#7a5200")))
})
output$dl_ecopath_checks <- downloadHandler(function() paste0("ecopath_input_checks_", .stamp(), ".csv"),
  function(file) { ch <- .ec_checks(); req(ch); fwrite(ch, file, sep = ";", dec = ",") })

output$dl_mgmt <- downloadHandler(function() paste0("management_measures_", .stamp(), ".zip"), function(file) {
  d <- file.path(.git_dir, "data", "management_measures")
  if (!dir.exists(d)) stop("Folder not found: ", d)
  old <- setwd(d); on.exit(setwd(old))
  f <- list.files(".", recursive = TRUE)
  if (requireNamespace("zip", quietly = TRUE)) zip::zip(file, f) else utils::zip(file, f, flags = "-q")
})
## --- Management areas as ASCII maps (management explorer) --------------------
## Grids: the page's Ecospace grids (their depth_used.asc: same cells as the
## base map) and plain resolutions over the model area.
.mg_grids <- function() {
  g <- list.dirs(.esp_root(), recursive = FALSE)
  g <- g[file.exists(file.path(g, "depth_used.asc"))]
  c(stats::setNames(g, paste0("Model grid: ", basename(g))),
    c("1 arc-min" = "1", "2 arc-min" = "2", "5 arc-min" = "5", "10 arc-min" = "10", "30 arc-min" = "30"))
}
observe({ run_state(); ch <- tryCatch(.mg_grids(), error = function(e) c("5 arc-min" = "5"))
  pick <- if (any(grepl("wmed_10arcmin$", ch))) ch[grepl("wmed_10arcmin$", ch)][1] else ch[1]
  updateSelectInput(session, "mg_grid", choices = ch, selected = isolate(if (!is.null(input$mg_grid) && input$mg_grid %in% ch) input$mg_grid else pick)) })
## Marine protected areas (WDPA, MAPAMED; pCloud data/Complementary data/
## protected_areas/): clipped to the model area by mgmt_protected_areas(), again
## when a download there is newer than the clipped file; sent to the map.
.pa_dir <- if (!is.na(.pcloud_dir)) file.path(.pcloud_dir, "data", "Complementary data", "protected_areas") else NA_character_
.pa_file <- if (!is.na(.pa_dir)) file.path(.pa_dir, "protected_areas_westmed.geojson") else NA_character_
.pa_read <- function() {
  if (is.na(.pa_dir) || !dir.exists(.pa_dir)) return(NULL)
  raw <- list.files(.pa_dir, "\\.(shp|gpkg)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (length(raw) && (!file.exists(.pa_file) || max(file.mtime(raw)) > file.mtime(.pa_file))) {
    if (!exists("mgmt_protected_areas", mode = "function")) source("lib_management_measures.R", local = FALSE)
    tryCatch(mgmt_protected_areas(.pa_dir, .pa_file), error = function(e) message("[Protected areas] ", conditionMessage(e)))
  }
  if (file.exists(.pa_file)) .pa_file else NULL
}
local({ f <- tryCatch(.pa_read(), error = function(e) NULL)
  session$sendCustomMessage("wm_pa_geojson", if (is.null(f)) "null" else paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "")) })
output$dl_mg_asc <- downloadHandler(
  filename = function() paste0("management_areas_", if (grepl("^[0-9]+$", input$mg_grid %||% "")) paste0(input$mg_grid, "arcmin") else basename(input$mg_grid %||% "grid"),
                               "_", input$mg_by, "_", .stamp(), ".zip"),
  content = function(file) {
    if (!exists("mgmt_ascii", mode = "function")) source("lib_management_measures.R", local = FALSE)
    f <- file.path(.git_dir, "data", "management_measures", "spatial_footprints.geojson")
    if (!file.exists(f)) stop("No spatial_footprints.geojson: run make_management_footprints.R first.")
    fp <- sf::st_read(f, quiet = TRUE)
    keep <- input$mg_kept
    if (!is.null(keep)) fp <- fp[fp$spatial_id %in% keep, ]
    pa_keep <- input$mg_pa_kept                                       # protected areas shown on the map
    if (length(pa_keep) && !identical(pa_keep, "none") && !is.null(f2 <- .pa_read())) {
      pa <- sf::st_read(f2, quiet = TRUE); pa <- pa[pa$pa_id %in% pa_keep, ]
      if (nrow(pa)) {
        pa <- sf::st_sf(spatial_id = gsub("[^A-Za-z0-9]+", "_", pa$pa_id), area_name = pa$name, restricted_gear = "",
                        restriction_type = paste0("protected area: ", pa$designation, " (IUCN ", pa$iucn, ", no-take: ", pa$no_take, ")"),
                        start_date = as.character(pa$status_year), end_date = "", legal_reference = paste(pa$source, pa$pa_id),
                        geometry = sf::st_geometry(pa))
        fp <- if (nrow(fp)) rbind(fp[, names(pa)], pa) else pa
      }
    }
    g <- input$mg_grid %||% "5"
    model_ext <- NULL
    for (d in list.dirs(.esp_root(), recursive = FALSE)) if (file.exists(file.path(d, "depth_used.asc"))) {
      model_ext <- as.vector(terra::ext(terra::rast(file.path(d, "depth_used.asc")))); break }
    grid <- if (dir.exists(g)) terra::rast(file.path(g, "depth_used.asc")) else as.numeric(g)
    td <- file.path(tempfile("mg_asc_")); on.exit(unlink(td, recursive = TRUE), add = TRUE)
    withProgress(message = "Drawing the areas on the grid", value = 0.3,
      p <- mgmt_ascii(fp, grid, td, value = input$mg_val %||% "binary", by = input$mg_by %||% "gear", ext = model_ext))
    old <- setwd(td); on.exit(setwd(old), add = TRUE)
    fl <- c(basename(p), "README.txt")
    if (requireNamespace("zip", quietly = TRUE)) zip::zip(file, fl) else utils::zip(file, fl, flags = "-q")
  })
output$dl_workbook <- downloadHandler(function() paste0("ecopath_ecosim_inputs_", .stamp(), ".xlsx"), .send_file(function() .wb_path))
## --- Fleet explorer (Results): landings, discards and effort by fleet --------
.fleet_dat <- reactive({
  run_state()
  if (is.na(.out_dir) || !file.exists(.wb_path)) return(NULL)
  rd <- function(sh) tryCatch(openxlsx::read.xlsx(.wb_path, sh, check.names = FALSE, sep.names = " "), error = function(e) NULL)
  L <- rd("Ecopath_L"); D <- rd("Ecopath_Di"); if (is.null(L)) return(NULL)
  mat <- function(x) { if (is.null(x)) return(NULL); cols <- setdiff(names(x), c("FG_num", "FG_name"))
    m <- as.matrix(as.data.frame(lapply(x[cols], function(v) suppressWarnings(as.numeric(v))))); m[!is.finite(m)] <- 0
    dimnames(m) <- list(as.character(x$FG_name), cols); m }
  Lm <- mat(L); Dm <- mat(D)
  if (!is.null(Dm)) { Dm2 <- Lm * 0; cc <- intersect(colnames(Dm), colnames(Lm)); rr <- intersect(rownames(Dm), rownames(Lm)); Dm2[rr, cc] <- Dm[rr, cc]; Dm <- Dm2 } else Dm <- Lm * 0
  ef <- c(file.path(.out_dir, "fisheries", "Fishing_Effort_by_Fleet.csv"), file.path(.out_dir, "fisheries", "intermediate", "Fishing_Effort_by_Fleet.csv"))
  ef <- ef[file.exists(ef)][1]
  E <- if (!is.na(ef)) tryCatch(as.data.frame(fread(ef)), error = function(e) NULL)
  list(L = Lm, D = Dm, E = E)
})
observe({
  d <- .fleet_dat(); if (is.null(d)) return()
  ch <- if (identical(input$fleet_view_mode, "fg")) rownames(d$L)[rowSums(d$L + d$D) > 0] else .fleet_order(colnames(d$L)[colSums(d$L + d$D) > 0])
  cur <- intersect(isolate(input$fleet_explore), ch)
  updateSelectizeInput(session, "fleet_explore", choices = ch, selected = if (length(cur)) cur else ch[1])
})
## fleets by country, then gear (alphabetical); the unresolved column last
.fleet_order <- function(v) v[order(grepl("not resolved", v, ignore.case = TRUE), tolower(v))]
.fleet_short <- function(v, n = 36) ifelse(nchar(v) > n, paste0(substr(v, 1, n - 1), "\u2026"), v)
.fleet_pal <- function(n) if (n <= 8) c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#CC79A7", "#56B4E9", "#8C6D31", "#7F7F7F")[seq_len(n)] else grDevices::hcl.colors(n, "Dark 3")
## selected fleets (or FGs) x the other dimension: matrix of the chosen catch
.fleet_sel <- reactive({
  d <- .fleet_dat(); k <- input$fleet_explore
  if (is.null(d) || !length(k)) return(NULL)
  byfg <- identical(input$fleet_view_mode, "fg")
  k <- intersect(k, if (byfg) rownames(d$L) else colnames(d$L)); if (!length(k)) return(NULL)
  L <- if (byfg) t(d$L[k, , drop = FALSE]) else d$L[, k, drop = FALSE]      # rows = axis categories, columns = selected
  D <- if (byfg) t(d$D[k, , drop = FALSE]) else d$D[, k, drop = FALSE]
  if (identical(input$fleet_view_what, "L")) D <- D * 0
  if (identical(input$fleet_view_what, "D")) L <- L * 0
  Lf <- L; Df <- D
  if (byfg && identical(input$fleet_view_group, "country")) {
    ## all the fleets of a country together (fleet names start with its code)
    cn <- c(ALG = "Algeria", FRA = "France", ITA = "Italy", MOR = "Morocco", SPA = "Spain", TUN = "Tunisia")
    pre <- toupper(sub(" .*$", "", rownames(L)))
    g <- ifelse(pre %in% names(cn), cn[pre], ifelse(grepl("recreational", rownames(L), ignore.case = TRUE), "Recreational", rownames(L)))
    L <- rowsum(L, g, reorder = FALSE); D <- rowsum(D, g, reorder = FALSE)
  }
  list(L = L, D = D, Lf = Lf, Df = Df, k = k, byfg = byfg)
})
output$fleet_plot_catch <- renderPlot({
  x <- .fleet_sel()
  if (is.null(x)) return(.gg_msg(if (is.null(.fleet_dat())) "No workbook yet: run 02 fisheries." else "Pick a fleet or an FG."))
  tot <- rowSums(x$L + x$D); o <- order(tot, decreasing = TRUE); o <- o[tot[o] > 0]; n_all <- length(o); o <- head(o, 25)
  if (!length(o)) return(.gg_msg("No catch."))
  one <- length(x$k) == 1; cl <- names(tot)[o]
  df <- if (one) rbind(data.frame(cat = cl, grp = "Landings", v = x$L[o, 1]), data.frame(cat = cl, grp = "Discards", v = x$D[o, 1])) else
    do.call(rbind, lapply(seq_along(x$k), function(j) data.frame(cat = cl, grp = x$k[j], v = (x$L + x$D)[o, j])))
  df <- df[df$v > 0, , drop = FALSE]
  lev <- if (one) c("Landings", "Discards") else x$k
  df$cat <- factor(df$cat, levels = rev(cl)); df$grp <- factor(df$grp, levels = lev)
  cols <- if (one) c(Landings = "#0072B2", Discards = "#E69F00") else setNames(.fleet_pal(length(x$k)), x$k)
  tt <- data.frame(cat = factor(cl, levels = rev(cl)), v = unname(tot[o]))
  by <- if (x$byfg) (if (identical(input$fleet_view_group, "country")) "catch by country (all its fleets)" else "catch by fleet") else "catch by FG"
  ggplot2::ggplot(df, ggplot2::aes(v, cat)) +
    ggplot2::geom_col(ggplot2::aes(fill = grp), width = 0.72, position = ggplot2::position_stack(reverse = TRUE)) +
    ggplot2::geom_text(data = tt, ggplot2::aes(v, cat, label = formatC(signif(v, 2), format = "g")), hjust = -0.15, size = 3.2, colour = "grey30") +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.14))) +
    ggplot2::scale_y_discrete(labels = function(v) .gg_short(v, 34)) +
    ggplot2::scale_fill_manual(values = cols, labels = function(v) .gg_short(v, 28), drop = TRUE) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = if (length(lev) > 3) 2 else 1, byrow = TRUE)) +
    ggplot2::labs(x = "t/km² per year (mean of the Ecopath years)", y = NULL,
                  title = if (one) .gg_short(x$k, 46) else paste0(length(x$k), if (x$byfg) " FGs" else " fleets"),
                  subtitle = paste0(by, if (n_all > 25) paste0(" (top 25 of ", n_all, ")") else "", " · total ", signif(sum(tot), 3), " t/km²/year")) +
    .gg_th(12) + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}, res = 96)
output$fleet_plot_effort <- renderPlot({
  x <- .fleet_sel(); d <- .fleet_dat()
  if (is.null(x)) return(.gg_msg(""))
  ## fleets to draw: the selected ones, or the (up to 6) fleets that catch most of the selected FGs
  fl <- if (x$byfg) { t <- rowSums(x$Lf + x$Df); names(head(sort(t[t > 0], decreasing = TRUE), 6)) } else x$k
  E <- d$E; vc <- if (!is.null(E)) intersect(c("nom_active_kWdays_effective", "nom_active_kWdays"), names(E))[1] else NA
  ok <- !is.null(E) && !is.na(vc) && "Fleet" %in% names(E)
  ye <- tryCatch(as.integer(input$ecopath_years), error = function(e) NULL)
  ser <- if (ok) lapply(setNames(fl, fl), function(f) {
    e <- E[E$Fleet == f, , drop = FALSE]; if (!nrow(e)) return(NULL)
    e <- stats::aggregate(e[[vc]], list(Year = e$Year), sum, na.rm = TRUE); e <- e[order(e$Year), ]
    ref <- if (length(ye) == 2) mean(e$x[e$Year >= ye[1] & e$Year <= ye[2]], na.rm = TRUE) else NA
    if (!is.finite(ref) || ref <= 0) ref <- e$x[which(e$x > 0)[1]]
    data.frame(Year = e$Year, y = e$x / ref)
  }) else list()
  ser <- ser[!vapply(ser, is.null, logical(1))]
  if (!length(ser)) return(.gg_msg("No effort series for the selected fleets\n(rerun 02 for the effort by EwE fleet)"))
  df <- do.call(rbind, lapply(names(ser), function(f) cbind(ser[[f]], Fleet = f))); df$Fleet <- factor(df$Fleet, levels = names(ser))
  cols <- if (!x$byfg && length(x$k) > 1) setNames(.fleet_pal(length(x$k)), x$k)[names(ser)] else setNames(.fleet_pal(length(ser)), names(ser))
  if (length(ser) == 1) cols[] <- "#2c3e50"
  g <- ggplot2::ggplot(df, ggplot2::aes(Year, y, colour = Fleet))
  if (length(ye) == 2) g <- g + ggplot2::annotate("rect", xmin = ye[1] - 0.5, xmax = ye[2] + 0.5, ymin = -Inf, ymax = Inf, fill = "grey60", alpha = 0.15)
  g + ggplot2::geom_hline(yintercept = 1, colour = "grey55", linetype = "dashed") +
    ggplot2::geom_line(linewidth = 1, na.rm = TRUE) + ggplot2::geom_point(size = 1.1, na.rm = TRUE) +
    ggplot2::scale_colour_manual(values = cols, labels = function(v) .gg_short(v, 26)) +
    ggplot2::expand_limits(y = 0) + ggplot2::scale_x_continuous(breaks = function(l) unique(round(pretty(l)))) +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 2, override.aes = list(linewidth = 1.4))) +
    ggplot2::labs(x = NULL, y = "Effort index (Ecopath years = 1)", title = if (x$byfg) "Ecosim effort of the fleets that catch most" else "Ecosim effort",
                  subtitle = "Shaded: Ecopath years") + .gg_th(12)
}, res = 96)

## --- Diet viewer (card 2): the diet of each source, side by side ------------
.diet_tabs <- reactive({
  run_state()
  d <- file.path(.out_dir, "diet"); if (is.na(.out_dir) || !dir.exists(d)) return(NULL)
  rd <- function(f, col = "weight") {
    f <- c(file.path(d, f), file.path(d, "intermediate", f)); f <- f[file.exists(f)][1]
    if (is.na(f)) return(NULL)
    x <- tryCatch(fread(f), error = function(e) NULL)
    if (is.null(x) || !all(c("predator_fg", "prey_fg", col) %in% names(x))) return(NULL)
    x <- data.frame(predator_fg = x$predator_fg, prey_fg = x$prey_fg, weight = suppressWarnings(as.numeric(x[[col]])), stringsAsFactors = FALSE)
    x[is.finite(x$weight) & x$weight > 0, , drop = FALSE]
  }
  ## always the three sources (and the model's matrix); an empty one says why
  out <- list(Model = rd("diet_main_vs_reference_REVIEW.csv", "main"), dietcalcR = rd(file.path("dietcalc", "dietcalc_fg_diet.csv")),
              MAISHA = rd(file.path("MAISHA", "maisha_diet_matrix_fg_long.csv")), `FishBase / SeaLifeBase` = rd(file.path("FishBase", "fishbase_diet_matrix_fg_long.csv")))
  st <- file.path(d, "dietcalc", "dietcalc_status.txt")
  why <- c(Model = "run 04 diets", dietcalcR = if (file.exists(st)) paste(readLines(st, warn = FALSE)[2], collapse = " ") else "dietcalcR not ticked in card 2, or 04 not run since",
           MAISHA = "MAISHA not ticked in card 2, or no MAISHA records", `FishBase / SeaLifeBase` = "FishBase not ticked in card 2, or no FishBase records")
  attr(out, "why") <- why
  pv <- c(file.path(d, "diet_provenance_by_predator_fg.csv"), file.path(d, "intermediate", "diet_provenance_by_predator_fg.csv")); pv <- pv[file.exists(pv)][1]
  attr(out, "prov") <- if (!is.na(pv)) tryCatch(as.data.frame(fread(pv)), error = function(e) NULL)
  out
})
## FG number of each FG name (workbook FG list, else the FG summary table)
.diet_fg_num <- function(nm) {
  fl <- tryCatch(.fg_list(), error = function(e) NULL)
  if (is.null(fl)) { fg <- tryCatch(.fg_sum()$table, error = function(e) NULL)
    if (!is.null(fg) && all(c("FG_num", "FG_name") %in% names(fg))) fl <- data.frame(FG_num = as.integer(fg$FG_num), FG_name = as.character(fg$FG_name)) }
  if (is.null(fl)) return(setNames(rep(NA_integer_, length(nm)), nm))
  setNames(as.integer(fl$FG_num[match(nm, fl$FG_name)]), nm)
}
## FGs sorted by FG number (names without a number last, alphabetically)
.diet_fg_order <- function(nm) { nm <- unique(as.character(nm)); if (!length(nm)) return(character(0)); n <- .diet_fg_num(nm); nm[order(is.na(n), n, nm)] }
observe({
  t <- .diet_tabs(); if (is.null(t) || !length(t)) return()
  preds <- .diet_fg_order(unique(unlist(lapply(t, function(x) if (!is.null(x)) x$predator_fg))))
  updateSelectInput(session, "diet_view_pred", choices = preds, selected = if (isTRUE(isolate(input$diet_view_pred) %in% preds)) isolate(input$diet_view_pred) else preds[1])
  updateSelectInput(session, "diet_view_src1", choices = names(t), selected = if (isTRUE(isolate(input$diet_view_src1) %in% names(t))) isolate(input$diet_view_src1) else names(t)[1])
  updateCheckboxGroupInput(session, "diet_view_src", choices = names(t), selected = names(t), inline = TRUE)
})
.diet_cols <- c(Model = "#333333", dietcalcR = "#d62728", MAISHA = "#1f77b4", `FishBase / SeaLifeBase` = "#2ca02c")
.diet_pred_data <- reactive({
  t <- .diet_tabs(); p <- input$diet_view_pred
  if (is.null(t) || is.null(p) || !nzchar(p)) return(NULL)
  src <- intersect(names(t), input$diet_view_src); src <- src[!vapply(t[src], is.null, logical(1))]; if (!length(src)) return(NULL)
  l <- lapply(src, function(s) { x <- t[[s]][t[[s]]$predator_fg == p, , drop = FALSE]; if (nrow(x)) tapply(x$weight, x$prey_fg, sum) else numeric(0) })
  names(l) <- src
  prey <- unique(unlist(lapply(l, names))); if (!length(prey)) return(NULL)
  m <- sapply(l, function(v) { o <- v[prey]; o[is.na(o)] <- 0; unname(o) }); if (is.null(dim(m))) m <- matrix(m, nrow = length(prey), dimnames = list(NULL, src))
  rownames(m) <- prey
  m <- m[apply(m, 1, max) >= 0.01, , drop = FALSE]
  m[order(apply(m, 1, max)), , drop = FALSE]
})
output$diet_view_ui <- renderUI({
  h <- if (identical(input$diet_view_mode, "matrix")) 900 else { m <- .diet_pred_data(); max(320, 60 + (if (is.null(m)) 4 else nrow(m)) * (14 + 9 * (if (is.null(m)) 1 else ncol(m)))) }
  plotOutput("diet_view_plot", height = paste0(h, "px"))
})
output$diet_view_plot <- renderPlot({
  t <- .diet_tabs()
  if (is.null(t) || !length(t)) return(.gg_msg("No diet outputs yet: run 04 diets."))
  if (identical(input$diet_view_mode, "matrix")) {
    s <- input$diet_view_src1; x <- t[[s]]
    if (is.null(x)) return(.gg_msg(paste0("No ", s, " diet in the last run:\n", attr(t, "why")[[s]])))
    pr <- .diet_fg_order(unique(x$predator_fg)); py <- .diet_fg_order(unique(x$prey_fg))
    x <- stats::aggregate(weight ~ predator_fg + prey_fg, data = x, FUN = sum)
    .num <- .diet_fg_num(unique(c(pr, py)))
    .lab <- function(v) .gg_short(ifelse(is.na(.num[v]), v, paste(.num[v], v)), 30)   # "12 Hake"
    x$pred <- factor(x$predator_fg, levels = pr); x$prey <- factor(x$prey_fg, levels = rev(py))
    return(ggplot2::ggplot(x, ggplot2::aes(pred, prey, fill = pmin(weight, 1))) +
      ggplot2::geom_tile(colour = "white", linewidth = 0.25) +
      ggplot2::scale_fill_gradientn(colours = grDevices::hcl.colors(30, "YlOrRd", rev = TRUE), limits = c(0, 1), labels = function(v) paste0(round(100 * v), "%"), name = "Share of\nthe diet") +
      ggplot2::scale_x_discrete(labels = .lab, drop = FALSE, position = "top") + ggplot2::scale_y_discrete(labels = .lab, drop = FALSE) +
      ggplot2::labs(x = "Predator (columns, by FG number)", y = "Prey (rows, by FG number)", title = paste0("Diet matrix: ", s), subtitle = "Columns = predators, rows = prey, both sorted by FG number (as in EwE)") +
      .gg_th(11, "right") +
      ggplot2::theme(axis.text.x.top = ggplot2::element_text(angle = 90, hjust = 0, vjust = 0.5, size = 7), axis.text.y = ggplot2::element_text(size = 7),
                     legend.title = ggplot2::element_text(size = 9, colour = "grey30"), panel.grid = ggplot2::element_blank()))
  }
  m <- .diet_pred_data()
  if (is.null(m) || !nrow(m)) return(.gg_msg("No diet for this predator in the ticked sources."))
  miss <- setdiff(intersect(names(t), input$diet_view_src), colnames(m))
  prov <- attr(t, "prov"); pl <- if (!is.null(prov) && input$diet_view_pred %in% prov$FG_name) prov$diet_source[match(input$diet_view_pred, prov$FG_name)] else NA
  df <- data.frame(prey = rep(rownames(m), ncol(m)), src = rep(colnames(m), each = nrow(m)), v = as.vector(m))
  df$prey <- factor(df$prey, levels = rownames(m)); df$src <- factor(df$src, levels = colnames(m))
  ggplot2::ggplot(df, ggplot2::aes(v, prey, fill = src)) +
    ggplot2::geom_col(position = ggplot2::position_dodge2(reverse = TRUE, padding = 0.1), width = 0.85) +
    ggplot2::scale_fill_manual(values = .diet_cols) +
    ggplot2::scale_x_continuous(labels = function(v) paste0(round(100 * v), "%"), expand = ggplot2::expansion(mult = c(0, 0.05)), limits = c(0, max(0.05, max(m)))) +
    ggplot2::scale_y_discrete(labels = function(v) .gg_short(v, 34)) +
    ggplot2::labs(x = "Share of the diet", y = NULL, title = input$diet_view_pred,
                  subtitle = if (!is.na(pl)) paste0("Model diet from: ", pl) else NULL,
                  caption = if (length(miss)) paste0("No diet for this predator from ", paste(miss, collapse = ", "),
                                                     if ("dietcalcR" %in% miss && is.null(t$dietcalcR)) paste0(" (dietcalcR: ", attr(t, "why")[["dietcalcR"]], ")") else "") else NULL) +
    .gg_th(12, "top") + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}, res = 96)

## --- dietcalcR outputs (Diet explorer, mode "dc"): the tables of diet/dietcalc/
.dc_files <- c(pedigree = "dietcalc_diet_pedigree.csv", coverage = "dietcalc_coverage_REVIEW.csv", matching = "dietcalc_species_matching.csv",
               studies = "01_studies_table.csv", record_scores = "02_diets_table.csv", fgs = "03_functional_groups_table.csv",
               consumers = "04_consumers_table.csv", ewe_matrix = "05_ewe_diet_matrix.csv", ewe_pedigree = "06_ewe_diet_pedigree.csv",
               ewe_table = "07_ewe_diet_table.csv", colsums = "08_ewe_matrix_column_sums_verification.csv",
               selected = "dietcalc_selected_studies.csv", study_scores = "dietcalc_study_scores.csv",
               merged = "dietcalc_selection_diets_merged.csv", mismatch = "dietcalc_fg_vs_01_biomass_REVIEW.csv")
.dc_dir <- function() file.path(.out_dir, "diet", "dietcalc")
.dc_tab <- reactive({
  run_state(); w <- input$diet_dc_what
  if (is.null(w) || identical(w, "summary") || is.na(.out_dir)) return(NULL)
  f <- file.path(.dc_dir(), .dc_files[[w]]); if (!file.exists(f)) return(NULL)
  tryCatch(as.data.frame(fread(f)), error = function(e) NULL)
})
observe({
  run_state()
  f <- file.path(.dc_dir(), "dietcalc_species_matching.csv")
  fg <- if (!is.na(.out_dir) && file.exists(f)) tryCatch(unique(as.character(fread(f)$FG_name)), error = function(e) character(0)) else character(0)
  fg <- .diet_fg_order(fg[!is.na(fg) & nzchar(fg)])
  updateSelectInput(session, "diet_dc_fg", choices = c("All" = "", fg), selected = if (isTRUE(isolate(input$diet_dc_fg) %in% fg)) isolate(input$diet_dc_fg) else "")
})
.dc_filtered <- reactive({
  x <- .dc_tab(); g <- input$diet_dc_fg
  if (is.null(x) || is.null(g) || !nzchar(g)) return(x)
  fgc <- intersect(c("FG_name", "predator_FG", "FG_app", "PredatorFG", "Consumer", "consumer_FG", "functional_group", "Name"), names(x))
  if (!length(fgc)) return(x)
  keep <- Reduce(`|`, lapply(fgc, function(cc) { v <- as.character(x[[cc]]); !is.na(v) & (v == g | grepl(paste0("(^| \\| )", gsub("([][{}()+*^$.|?\\\\])", "\\\\\\1", g), "( \\| |$)"), v)) }))
  x[keep, , drop = FALSE]
})
output$diet_dc_n <- renderText({
  w <- input$diet_dc_what; if (is.null(w) || w %in% c("summary", "pedigree")) return("")
  x <- .dc_filtered(); if (is.null(x)) "" else paste0(nrow(x), " rows", if (nrow(x) > 500) " (first 500 shown; all in the download)" else "")
})
output$diet_dc_ui <- renderUI({
  w <- input$diet_dc_what; if (is.null(w)) return()
  st <- file.path(.dc_dir(), "dietcalc_status.txt")
  if (is.na(.out_dir) || !file.exists(st))
    return(tags$div(class = "wm-help", "No dietcalcR outputs yet: tick dietcalcR in card 2 and run 04 diets."))
  if (w == "summary") return(verbatimTextOutput("diet_dc_summary"))
  if (w == "pedigree") return(plotOutput("diet_dc_ped", height = "640px"))
  if (is.null(.dc_tab())) return(tags$div(class = "wm-help", paste0("No ", .dc_files[[w]], " in the last run (", paste(readLines(st, warn = FALSE)[2], collapse = " "), ").")))
  tags$div(style = "max-height:620px; overflow:auto; font-size:0.85em", tableOutput("diet_dc_table"))
})
output$diet_dc_summary <- renderText({
  run_state(); d <- .dc_dir()
  f <- file.path(d, c("dietcalc_status.txt", "run_summary.txt")); f <- f[file.exists(f)]
  paste(unlist(lapply(f, readLines, warn = FALSE)), collapse = "\n")
})
output$diet_dc_table <- renderTable({
  x <- .dc_filtered(); if (is.null(x)) return(NULL)
  x <- utils::head(x, 500)
  num <- vapply(x, is.numeric, logical(1)); x[num] <- lapply(x[num], function(v) signif(v, 4))
  x
}, striped = TRUE, spacing = "xs", na = "")
output$diet_dc_ped <- renderPlot({
  run_state(); f <- file.path(.dc_dir(), "dietcalc_diet_pedigree.csv")
  if (!file.exists(f)) return(.gg_msg("No dietcalcR diet pedigree in the last run."))
  x <- as.data.frame(fread(f)); x <- x[is.finite(x$diet_pedigree), , drop = FALSE]
  if (!nrow(x)) return(.gg_msg("dietcalcR gave no diet pedigree."))
  x <- x[match(rev(unique(.diet_fg_order(x$FG_name))), x$FG_name), , drop = FALSE]
  prov <- attr(.diet_tabs(), "prov"); used <- !is.null(prov) && "diet_source" %in% names(prov)
  usedv <- if (used) x$FG_name %in% prov$FG_name[prov$diet_source == "dietcalc"] else rep(TRUE, nrow(x))
  hl <- !is.null(input$diet_dc_fg) && nzchar(input$diet_dc_fg)
  x$lab <- factor(x$FG_name, levels = unique(x$FG_name))
  x$use <- factor(ifelse(usedv, "used in the model's diet", "not used (another source)"), levels = c("used in the model's diet", "not used (another source)"))
  x$a <- if (hl) ifelse(x$FG_name == input$diet_dc_fg, 1, 0.35) else 1
  ggplot2::ggplot(x, ggplot2::aes(diet_pedigree, lab, fill = use, alpha = a)) +
    ggplot2::geom_col(width = 0.75) + ggplot2::scale_alpha_identity() +
    ggplot2::scale_fill_manual(values = c("used in the model's diet" = "#d62728", "not used (another source)" = "grey70"), drop = FALSE) +
    ggplot2::scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
    ggplot2::scale_y_discrete(labels = function(v) .gg_short(v, 34)) +
    ggplot2::labs(x = "Diet pedigree index (0-1)", y = NULL, title = "dietcalcR diet pedigree by predator FG") +
    .gg_th(12, "top") + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(size = 8))
}, res = 96)

## the diet matrix of each source (Metaweb, MAISHA, FishBase, dietcalc), the reference matrix and where each FG's diet came from
output$dl_diet_src <- downloadHandler(
  filename = function() paste0("diet_by_source_", .stamp(), ".zip"),
  content = function(file) {
    d <- file.path(.out_dir, "diet"); if (!dir.exists(d)) stop("No diet outputs - run 04 first.")
    old <- setwd(d); on.exit(setwd(old))
    f <- c(list.files(c("Metaweb", "MAISHA", "FishBase", "dietcalc")[dir.exists(c("Metaweb", "MAISHA", "FishBase", "dietcalc"))], recursive = TRUE, full.names = TRUE),
           list.files(".", pattern = "reference|provenance|main_vs_reference", recursive = TRUE))
    f <- unique(f[file.exists(f)])
    if (!length(f)) stop("No per-source diet tables yet - run 04.")
    if (requireNamespace("zip", quietly = TRUE)) zip::zip(file, f) else utils::zip(file, f, flags = "-q")
  })
output$dl_diet     <- downloadHandler(function() paste0("diet_matrix_main_vs_reference_", .stamp(), ".xlsx"), .send_file(function() .diet_path))
output$dl_review   <- downloadHandler(function() paste0("WMed_EwE_REVIEW_tables_", .stamp(), ".zip"), .send_zip("REVIEW"))
output$dl_all      <- downloadHandler(function() paste0("WMed_EwE_all_tables_", .stamp(), ".zip"), .send_zip("."))
## EwE import tables (lib_ewe_export.R) from the workbook of the run shown
output$dl_ewe <- downloadHandler(
  function() { m <- gsub("[^A-Za-z0-9_.-]+", "_", if (nzchar(.or(input$ewe_model, ""))) input$ewe_model else "EwE_model")
               if (identical(input$ewe_fmt, "xlsx")) paste0(m, "-EwE_input.xlsx") else paste0(m, "-EwE_input_csv.zip") },
  function(file) {
    if (is.na(.wb_path) || !file.exists(.wb_path)) stop("No workbook yet - run the pipeline.")
    if (!exists("write_ewe_tables", mode = "function")) source("lib_ewe_export.R", local = FALSE)
    td <- tempfile("ewe"); dir.create(td)
    m <- if (nzchar(.or(input$ewe_model, ""))) input$ewe_model else "EwE_model"
    fc <- if (!is.na(.pcloud_dir)) file.path(.pcloud_dir, "data", "fisheries", "fleet_costs_ewe.csv") else NULL
    p <- write_ewe_tables(.wb_path, td, m, if (identical(input$ewe_fmt, "xlsx")) "xlsx" else "csv", if (is.null(input$ewe_dec)) "," else input$ewe_dec,
                          fleet_cost_file = fc)
    if (identical(input$ewe_fmt, "xlsx")) file.copy(p[1], file, overwrite = TRUE) else {
      old <- setwd(td); on.exit(setwd(old), add = TRUE)
      if (requireNamespace("zip", quietly = TRUE)) zip::zip(file, basename(p)) else utils::zip(file, basename(p), flags = "-q")
    }
  })
output$dl_info <- renderUI({
  last_finished()
  if (is.na(.wb_path) || !file.exists(.wb_path)) return(tags$small(class = "text-muted", " No workbook yet - run the pipeline."))
  tags$small(class = "text-muted", sprintf(" Workbook written %s; %d tables in the output folder.",
                                           format(file.mtime(.wb_path), "%d %b %Y, %H:%M"), length(.out_tables("."))))
})

## --- Setup check (card 0): what a new computer needs ------------------------
## One line per item: ok / problem and what to do. Nothing is installed or
## changed here; it only looks.
.setup_items <- function() {
  row <- function(item, ok, detail, fix = "") data.frame(item = item, ok = ok, detail = detail, fix = fix, stringsAsFactors = FALSE)
  out <- list()
  out[[1]] <- row("Repository", !is.na(.git_dir) && file.exists(file.path(.git_dir, "WMed-EwEbuilder", "01_biomass.R")), .show_path(.git_dir))
  pc <- .paths$pcloud_dir
  out[[2]] <- row("Data folder (local copy)", isTRUE(.paths$using_local_copy) || (!is.na(pc) && dir.exists(pc)),
                  if (is.na(pc)) "not found" else paste0(.show_path(pc), if (isTRUE(.paths$using_local_copy)) " (local copy)" else " (shared folder - a local copy is made on the first run)"),
                  "Start pCloud Drive, or set the folder above (card 0).")
  out[[3]] <- row("FG table", !is.na(pc) && file.exists(file.path(pc, "data", "FG_WMed_2026.csv")),
                  if (is.na(pc)) "-" else .show_path(file.path(pc, "data", "FG_WMed_2026.csv")), "Check that pCloud has finished syncing the data folder.")
  wr <- !is.na(.base_out) && dir.exists(.base_out) && {
    tf <- file.path(.base_out, ".write_test"); ok <- tryCatch(file.create(tf), error = function(e) FALSE); unlink(tf); isTRUE(ok) }
  out[[4]] <- row("Output folder writable", wr, if (is.na(.base_out)) "not set" else .show_path(.base_out), "Choose another output folder above.")
  need <- c("data.table", "ggplot2", "openxlsx", "readxl", "sf", "terra", "raster", "rfishbase", "duckdbfs", "worrms",
            "httr", "jsonlite", "ncdf4", "pdftools", "TropFishR", "ragg", "patchwork", "shiny", "rmarkdown")
  miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
  out[[5]] <- row("R packages", !length(miss), if (length(miss)) paste("missing:", paste(miss, collapse = ", ")) else
                    paste0("all ", length(need), " core packages found (R ", getRversion(), ")"),
                  "They are installed on the first run (install_packages.R), or run source('install_packages.R') in the WMed-EwEbuilder folder.")
  old_to <- options(timeout = 8); on.exit(options(old_to), add = TRUE)
  net <- tryCatch({ con <- url("https://cloud.r-project.org", open = "rb"); close(con); TRUE }, error = function(e) FALSE, warning = function(w) FALSE)
  out[[6]] <- row("Internet", net, if (net) "reachable" else "no connection", "Needed for the first run (downloads) and for 05.")
  cli <- tryCatch({
    source(file.path(.git_dir, "WMed-EwEbuilder", "lib_cmems_phytoplankton_biomass.R"), local = TRUE)
    suppressMessages(ensure_copernicusmarine_cli(auto_install = FALSE))
  }, error = function(e) FALSE)
  out[[7]] <- row("Copernicus tool (05 only)", isTRUE(cli), if (isTRUE(cli)) Sys.which("copernicusmarine") else "copernicusmarine not found",
                  "Only needed for 05 environment (everything else runs without it). Press 'Install the Copernicus tool' below: it puts copernicusmarine in its own Python environment (~/.copernicusmarine-venv). Needs Python 3: on a Mac, run 'xcode-select --install' in the Terminal if it is missing; on Windows, install Python 3 from python.org (tick 'Add python.exe to PATH' in the installer), then restart R and press the button. Already installed with pip or conda? The page looks for it in the usual folders.")
  out[[8]] <- row("Copernicus login (05 only)", .cm_has_login(), if (.cm_has_login()) "saved on this computer" else "not saved",
                  "Use 'enter or change the login' in card 5 (environment and Ecospace).")
  do.call(rbind, out)
}
## Install copernicusmarine into ~/.copernicusmarine-venv (python3 -m venv +
## pip), from the setup check
observeEvent(input$cm_install, {
  ok <- withProgress(message = "Installing the Copernicus tool (1-3 min)...", value = 0.3, {
    tryCatch({
      source(file.path(.git_dir, "WMed-EwEbuilder", "lib_cmems_phytoplankton_biomass.R"), local = TRUE)
      old <- options(wmed.cmems_auto_install = TRUE); on.exit(options(old))
      isTRUE(ensure_copernicusmarine_cli(auto_install = TRUE))
    }, error = function(e) FALSE)
  })
  showNotification(if (ok) paste("copernicusmarine is installed:", Sys.which("copernicusmarine"))
                   else "Could not install copernicusmarine. Is Python 3 installed? Mac: 'xcode-select --install' in the Terminal. Windows: Python 3 from python.org with 'Add python.exe to PATH' ticked, then restart R. The rest of the pipeline works without it.",
                   type = if (ok) "message" else "error", duration = 12)
})
observeEvent(input$setup_check, {
  .pre_done$setup <- TRUE
  output$setup_report <- renderUI({
    x <- .setup_items()
    tags$table(class = "table table-sm small mt-2 mb-0",
      tags$tbody(lapply(seq_len(nrow(x)), function(i) tags$tr(
        tags$td(if (x$ok[i]) "\u2705" else "\u274C"), tags$td(tags$strong(x$item[i])),
        tags$td(tags$code(x$detail[i]), if (!x$ok[i] && nzchar(x$fix[i])) tags$div(class = "text-danger", x$fix[i]))))))
  })
})

## --- Run summary (card 7): what to look at after a run ----------------------
## Per script: the log of the last run, its errors and warnings; then the
## FGs with F > 1 and the FGs with no Ecopath B (from the REVIEW tables).
.last_logs <- function() {
  if (is.na(.out_dir)) return(character(0))
  f <- list.files(c(file.path(.out_dir, "logs"), .out_dir), "^\\d{8}_0[1-6]_.*_log\\.txt$", full.names = TRUE)
  if (!length(f)) return(character(0))
  step <- sub("^\\d{8}_(0[1-6])_.*$", "\\1", basename(f))
  f <- f[order(file.mtime(f), decreasing = TRUE)]; step <- sub("^\\d{8}_(0[1-6])_.*$", "\\1", basename(f))
  f <- f[!duplicated(step)]
  f[order(basename(f))]
}
output$dl_logs <- downloadHandler(function() paste0("WMed_EwE_logs_", .stamp(), ".zip"), function(file) {
  f <- .last_logs(); if (!length(f)) stop("No logs yet - run the pipeline first.")
  old <- setwd(.out_dir); on.exit(setwd(old))
  if (requireNamespace("zip", quietly = TRUE)) zip::zip(file, basename(f)) else utils::zip(file, basename(f), flags = "-q")
})
output$run_summary <- renderUI({
  last_finished()
  logs <- .last_logs()
  if (!length(logs)) return(NULL)
  rows <- lapply(logs, function(f) {
    l <- .utf8(readLines(f, warn = FALSE))
    err <- grep("^ERROR|^Error|ERROR:|\\bfailed\\b|FAILED|Execution halted|no data downloaded|rejected the|refused the login|No Copernicus Marine login", l, value = TRUE)
    err <- err[!grepl("error = function|0 error|taxonomy cache \\(", err)]   # cache notes are progress, not errors
    wrn <- grep("^Warning|^Aviso|Warning message|skipped -|could not|\\[download\\] nothing|FALLBACK", l, value = TRUE)
    wrn <- setdiff(wrn, err)
    ## Click a row's message to see every error and warning of that script
    ## (home folder shown as ~, so no user name on screen)
    .hm <- normalizePath(path.expand("~"), winslash = "/", mustWork = FALSE)
    all_msg <- gsub(.hm, "~", c(err, wrn), fixed = TRUE)
    first <- if (length(err)) tags$code(substr(all_msg[1], 1, 160)) else if (length(wrn)) tags$small(substr(all_msg[1], 1, 160)) else "ok"
    tags$tr(tags$td(sub("_log\\.txt$", "", sub("^\\d{8}_", "", basename(f)))),
            tags$td(format(file.mtime(f), "%d %b %H:%M")),
            tags$td(class = if (length(err)) "text-danger fw-bold" else "", length(err)),
            tags$td(length(wrn)),
            tags$td(if (length(all_msg) > 1 || (length(all_msg) == 1 && nchar(all_msg[1]) > 160))
              tags$details(tags$summary(style = "cursor: pointer;", first, tags$span(class = "text-primary ms-1", sprintf("(show all %d)", length(all_msg)))),
                tags$ol(class = "small mb-1 mt-1 ps-3", style = "max-height: 260px; overflow-y: auto;",
                  lapply(seq_along(all_msg), function(i) tags$li(class = if (i <= length(err)) "text-danger" else NULL, substr(all_msg[i], 1, 400)))))
              else first))
  })
  rd <- function(p) { f <- file.path(.out_dir, p); if (file.exists(f)) tryCatch(fread(f), error = function(e) NULL) else NULL }
  fhi <- rd("validation/F_above_1_REVIEW.csv"); nob <- rd("biomass/fg_missing_ecopath_B_REVIEW.csv")
  tags$div(class = "card mb-3", tags$div(class = "card-body py-2",
    tags$strong("Summary of the last run"),
    tags$table(class = "table table-sm small mb-2",
      tags$thead(tags$tr(tags$th("Script"), tags$th("Log written"), tags$th("Errors"), tags$th("Warnings / notes"), tags$th("First one"))),
      tags$tbody(rows)),
    if (!is.null(fhi) && nrow(fhi) && all(c("FG_name", "F") %in% names(fhi)))
      tags$div(class = "small", tags$strong(sprintf("F > 1 (%d FG): ", nrow(fhi))),
               paste(sprintf("%s %.2g", fhi$FG_name, fhi$F), collapse = ", "),
               " - see the 'F by country' figure for where it comes from."),
    if (!is.null(nob) && nrow(nob)) {
      nm <- if ("FG_name" %in% names(nob)) nob$FG_name else as.character(nob[[1]])
      det <- grepl("detritus|discard", nm, ignore.case = TRUE)     # detritus groups: no P/B or EE, B is not estimated
      tagList(
        if (any(!det)) tags$div(class = "small", tags$strong(sprintf("No Ecopath B (%d FG): ", sum(!det))),
                                paste(nm[!det], collapse = ", "), " - Ecopath estimates them from EE."),
        if (any(det)) tags$div(class = "small", tags$strong("Detritus group(s) without B: "), paste(nm[det], collapse = ", "),
                               " - Ecopath does not estimate a detritus biomass from EE; enter one in EwE if you have it (it only sets the detritus turnover)."))
    },
    tags$div(class = "small text-muted", "Full logs: 'Logs of the last run (.zip)' above, or the *_log.txt files in ", tags$code(.show_path(.out_dir)), ".")))
})

## --- Results: key plots and every plot in out_dir/plots ----------------------
## The PNGs are served straight from out_dir/plots (no copy); "?v=<time>"
## makes the browser fetch a plot again after a run rewrites it.
makeActiveBinding(".plot_dir", function() if (!is.na(.out_dir)) file.path(.out_dir, "plots") else NA_character_, environment())
## Served through the session (registerDataObj), which works inside Quarto;
## only files under out_dir/plots can be read this way.
.plot_url <- session$registerDataObj("wmplot", .base_out, function(data, req) {
  q <- shiny::parseQueryString(req$QUERY_STRING)
  data <- .plot_dir                                 # plots of the results folder shown now
  root <- normalizePath(data, mustWork = FALSE)
  f <- normalizePath(file.path(data, if (is.null(q$f)) "" else q$f), mustWork = FALSE)
  if (is.null(q$f) || !startsWith(f, root) || !file.exists(f) || dir.exists(f))
    return(list(status = 404L, headers = list("Content-Type" = "text/plain"), body = "not found"))
  list(status = 200L, headers = list("Content-Type" = "image/png", "Cache-Control" = "max-age=3600"),
       body = readBin(f, "raw", file.info(f)$size))
})
.key_plots <- c("Biomass by source"   = "biomass/biomass_by_fg_source.png",
                "Biomass series"      = "biomass/survey_fg_density_timeseries_regional.png",
                "Catch by FG"         = "fisheries/01_catches_per_FG.png",
                "Catch by FG x fleet" = "fisheries/07_catch_by_fg_and_fleet.png",
                "Discards by FG x fleet" = "fisheries/08_discards_by_fg_and_fleet.png",
                "Effort by fleet"     = "fisheries/05_effort_by_country_fleet.png",
                "P/B vs Q/B"          = "validation/fg_pb_qb_scatter.png",
                "F by FG"             = "validation/F_by_fg.png",
                "F vs assessments"    = "validation/12e_F_vs_stock_assessment.png",
                "F by country"        = "validation/12b_F_by_country.png",
                "F by fleet"          = "validation/12c_F_by_fleet.png",
                "F: catch vs biomass" = "validation/12d_F_catch_vs_biomass.png",
                "P/Q by FG"           = "validation/PQ_ratio_by_fg.png",
                "Diet matrix"         = "diets/diet_matrix_heatmap.png",
                "PREBAL"              = "validation/15_prebal.png",
                "B vs other models"   = "validation/15d_all_models_B.png",
                "P/B vs other models" = "validation/15d_all_models_PB.png",
                "Q/B vs other models" = "validation/15d_all_models_QB.png",
                "Phytoplankton sources" = "validation/11b_phytoplankton_sources.png",
                "Environment"         = "environment/environment_timeseries.png")

output$results <- renderUI({
  last_finished(); st <- run_state()
  files <- if (!is.na(.plot_dir)) list.files(.plot_dir, "\\.png$", recursive = TRUE) else character(0)
  if (!length(files)) return(tags$div(class = "alert alert-secondary py-2 small mb-0", "No plots yet - click Run pipeline."))
  mt <- file.mtime(file.path(.plot_dir, files)); names(mt) <- files
  src <- function(f) paste0(.plot_url, "&f=", utils::URLencode(f, reserved = TRUE), "&v=", as.integer(mt[[f]]))
  fmt <- function(t) format(t, "%d %b %Y, %H:%M")

  ## Where these plots come from
  newest <- max(mt)
  set <- .settings_lines()
  set <- gsub("\\s+", " ", trimws(sub("#.*", "", set[grepl("^(MODEL_GSAS|MODEL_AREA_BASIS|YEAR_ECOPATH|TS_YEARS|START_YEAR|END_YEAR|DROP_OUTLIERS)", set)])))
  from_here <- !is.null(run_finished()) && !is.null(run_started()) &&
               newest >= run_started() && newest <= run_finished() + 120
  banner <- if (identical(st, "running")) {
    tags$div(class = "alert alert-warning py-2 small", "A run is going. These are the previous plots; they are replaced when it finishes.")
  } else if (from_here && identical(st, "done")) {
    tags$div(class = "alert alert-success py-2 small",
             tags$strong("From the run started on this page "), sprintf("on %s, finished %s. ", fmt(run_started()), fmt(run_finished())),
             tags$br(), tags$code(paste(set, collapse = "; ")))
  } else {
    tags$div(class = "alert alert-info py-2 small",
             sprintf("Plots last written %s by a run outside this page (from the R console or another session).", fmt(newest)),
             if (!is.null(run_started())) sprintf(" The last run from this page was on %s.", fmt(run_started())))
  }

  ## Key plots: one tab each
  ids <- paste0("wm-key-", seq_along(.key_plots))
  key_nav <- tags$ul(class = "nav nav-tabs", role = "tablist",
    lapply(seq_along(.key_plots), function(i)
      tags$li(class = "nav-item", role = "presentation",
              tags$button(class = paste("nav-link", if (i == 1) "active"), type = "button", role = "tab",
                          `data-bs-toggle` = "tab", `data-bs-target` = paste0("#", ids[i]), names(.key_plots)[i]))))
  key_body <- tags$div(class = "tab-content",
    lapply(seq_along(.key_plots), function(i) {
      f <- .key_plots[[i]]
      tags$div(class = paste("tab-pane fade", if (i == 1) "show active"), id = ids[i], role = "tabpanel",
               if (f %in% files) tags$img(class = "wm-key-img", src = src(f), alt = basename(f))
               else tags$div(class = "alert alert-secondary small mt-2", "Not available yet: plots/", f))
    }))

  ## All plots: thumbnails, filter by folder, search by name
  folder <- dirname(files)
  ord <- order(folder, basename(files)); files <- files[ord]; folder <- folder[ord]
  counts <- table(folder)
  filt <- tags$div(class = "wm-filter",
    tags$button(type = "button", class = "btn btn-sm btn-outline-primary active", `data-folder` = "", sprintf("All (%d)", length(files))),
    lapply(names(counts), function(d)
      tags$button(type = "button", class = "btn btn-sm btn-outline-primary", `data-folder` = d, sprintf("%s (%d)", d, counts[[d]]))),
    tags$input(id = "wm-search", type = "search", class = "form-control form-control-sm", placeholder = "Search plot name"))
  grid <- tags$div(class = "wm-grid",
    lapply(seq_along(files), function(i)
      tags$div(class = "wm-thumb", `data-folder` = folder[i], `data-name` = tolower(basename(files[i])),
               tags$img(src = src(files[i]), loading = "lazy", alt = basename(files[i]), title = "Click to zoom"),
               tags$div(class = "wm-thumb-folder", folder[i]),
               tags$div(class = "wm-thumb-name", sub("\\.png$", "", basename(files[i]))))))

  tagList(
    banner,
    tags$ul(class = "nav nav-pills wm-view", role = "tablist",
      tags$li(class = "nav-item", tags$button(class = "nav-link active", type = "button", `data-bs-toggle` = "pill",
                                              `data-bs-target` = "#wm-view-key", "Key plots")),
      tags$li(class = "nav-item", tags$button(class = "nav-link", type = "button", `data-bs-toggle` = "pill",
                                              `data-bs-target` = "#wm-view-all", sprintf("All plots (%d)", length(files))))),
    tags$div(class = "tab-content",
      tags$div(class = "tab-pane fade show active", id = "wm-view-key", key_nav, key_body),
      tags$div(class = "tab-pane fade", id = "wm-view-all", filt, grid)),
    tags$small(class = "text-muted", "Click any plot to zoom. Plots are read from ", tags$code(.show_path(.plot_dir)), "."))
})

## --- FG explorer: one FG's Ecosim series from the workbook ----------------
## Reads the Ecosim_ts sheet (rows: Name, Type, ..., Target "N: FG", then one
## row per year) and plots the relative biomass, with the survey sampling
## band (index x (1 +/- 1.96 CV), from biomass/survey_index_cv_by_fg_year.csv)
## when the FG has one, and the catches and discards.
.ecosim_ts <- reactive({
  last_finished()
  if (is.na(.wb_path) || !file.exists(.wb_path)) return(NULL)
  x <- tryCatch(openxlsx::read.xlsx(.wb_path, "Ecosim_ts", colNames = FALSE), error = function(e) NULL)
  if (is.null(x) || nrow(x) < 11) return(NULL)
  lab <- trimws(as.character(x[[1]]))
  r_type <- which(lab == "Type")[1]; r_tgt <- which(lab == "Target")[1]; r_int <- which(lab == "Interval")[1]
  if (anyNA(c(r_type, r_tgt, r_int))) return(NULL)
  yrs <- suppressWarnings(as.integer(lab[(r_int + 1):nrow(x)]))
  out <- lapply(2:ncol(x), function(j) {
    tgt <- as.character(x[r_tgt, j]); if (is.na(tgt) || !grepl("^\\d+:", tgt)) return(NULL)
    data.frame(FG_num = as.integer(sub(":.*", "", tgt)), FG_name = trimws(sub("^\\d+:", "", tgt)),
               type = as.character(x[r_type, j]), Year = yrs,
               value = suppressWarnings(as.numeric(x[(r_int + 1):nrow(x), j])), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  if (is.null(out)) NULL else out[!is.na(out$Year) & !is.na(out$value), ]
})
## Ecopath baseline of each FG (Ecopath_B sheet): B in t/km2, the years it
## averages (the info sheet / column name), EE when B is left to Ecopath,
## and its source (Reference column).
.ecopath_b <- reactive({
  last_finished()
  if (is.na(.wb_path) || !file.exists(.wb_path)) return(NULL)
  x <- tryCatch(openxlsx::read.xlsx(.wb_path, "Ecopath_B", check.names = FALSE, sep.names = " "), error = function(e) NULL)
  if (is.null(x) || !all(c("FG_num", "Biomass") %in% names(x))) return(NULL)
  yc <- grep("^Biomass_\\d{4}(_\\d{4})?$", names(x), value = TRUE)
  yrs <- if (length(yc)) { v <- as.integer(unlist(regmatches(yc[1], gregexpr("\\d{4}", yc[1])))); seq(min(v), max(v)) } else integer(0)
  data.frame(FG_num = as.integer(x$FG_num), B = suppressWarnings(as.numeric(x$Biomass)),
             EE = if ("EE_input" %in% names(x)) suppressWarnings(as.numeric(x$EE_input)) else NA_real_,
             Ref = if ("Reference" %in% names(x)) as.character(x$Reference) else NA_character_,
             years = if (length(yrs)) paste(range(yrs), collapse = "-") else NA_character_,
             y0 = if (length(yrs)) min(yrs) else NA_integer_, y1 = if (length(yrs)) max(yrs) else NA_integer_, stringsAsFactors = FALSE)
})
.fmt_b <- function(v) if (!is.finite(v)) "-" else if (v == 0) "0" else if (v >= 0.01) formatC(v, format = "fg", digits = 3) else formatC(v, format = "e", digits = 2)
output$fg_explore_info <- renderUI({
  e <- .ecopath_b(); req(input$fg_explore)
  if (is.null(e)) return(NULL)
  r <- e[e$FG_num == as.integer(input$fg_explore), ]
  if (!nrow(r)) return(NULL)
  r <- r[1, ]
  ref <- if (is.na(r$Ref) || !nzchar(r$Ref)) "no source recorded" else r$Ref
  tags$div(class = "small mt-1",
    tags$strong("Ecopath B", if (!is.na(r$years)) paste0(" (", r$years, ")"), ": "),
    if (is.finite(r$B)) paste(.fmt_b(r$B), "t/km\u00b2") else
      if (is.finite(r$EE)) paste0("left to Ecopath (EE = ", r$EE, ")") else "none",
    tags$details(class = "d-inline ms-2", tags$summary(class = "d-inline text-muted", "source"),
                 tags$div(class = "text-muted", style = "white-space: normal;", ref)))
})
## Every FG of the workbook (FGs sheet, else Ecopath_B), also those without
## an Ecosim series; those are marked "(no series)" in the list.
.fg_list <- reactive({
  last_finished()
  if (is.na(.wb_path) || !file.exists(.wb_path)) return(NULL)
  sh <- tryCatch(openxlsx::getSheetNames(.wb_path), error = function(e) character(0))
  x <- NULL
  if ("FGs" %in% sh) x <- tryCatch(openxlsx::read.xlsx(.wb_path, "FGs", check.names = FALSE), error = function(e) NULL)
  if (is.null(x) || !all(c("FG_num", "FG_name") %in% names(x)))
    x <- tryCatch(openxlsx::read.xlsx(.wb_path, "Ecopath_B", check.names = FALSE, sep.names = " "), error = function(e) NULL)
  if (is.null(x) || !all(c("FG_num", "FG_name") %in% names(x))) return(NULL)
  unique(data.frame(FG_num = as.integer(x$FG_num), FG_name = as.character(x$FG_name), stringsAsFactors = FALSE))
})
observe({
  d <- .ecosim_ts(); fl <- .fg_list()
  fg <- rbind(if (!is.null(fl)) fl, if (!is.null(d) && nrow(d)) unique(d[, c("FG_num", "FG_name")]))
  if (is.null(fg) || !nrow(fg)) return()
  fg <- fg[!duplicated(fg$FG_num), ]; fg <- fg[order(fg$FG_num), ]
  has_b <- if (!is.null(d)) fg$FG_num %in% d$FG_num[d$type == "Biomass (relative)"] else rep(FALSE, nrow(fg))
  ch <- stats::setNames(fg$FG_num, paste0(fg$FG_num, " - ", fg$FG_name, ifelse(has_b, "", "  (no biomass series)")))
  updateSelectInput(session, "fg_explore", choices = ch, selected = { s <- isolate(input$fg_explore); if (is.null(s) || !s %in% ch) ch[1] else s })
})
## The two panels are built here and drawn as two plots (biomass, catches),
## so the biomass plot can be hovered: Shiny maps the mouse to data
## coordinates only for a single ggplot.
## FG biomass without q / with q per year (fg_biomass_q_by_year.csv, 01)
.fg_q_all <- reactive({
  .ecosim_ts()
  f <- file.path(.out_dir, "biomass", "fg_biomass_q_by_year.csv")
  if (is.na(.out_dir) || !file.exists(f)) return(NULL)
  tryCatch(as.data.frame(fread(f)), error = function(e) NULL)
})
.fg_q_year <- function(fg) { x <- .fg_q_all(); if (is.null(x)) NULL else x[x$FG_num == fg, , drop = FALSE] }
.fg_panels <- reactive({
  d <- .ecosim_ts()
  validate(need(!is.null(d) && nrow(d), "No Ecosim_ts sheet yet - run the pipeline (01 and 02)."))
  req(input$fg_explore)
  .fg_now <- as.integer(input$fg_explore)
  d <- d[d$FG_num == .fg_now, ]
  cvf <- file.path(.out_dir, "biomass", "survey_index_cv_by_fg_year.csv")
  b <- d[d$type == "Biomass (relative)", ]
  if (nrow(b) && file.exists(cvf)) {
    cv <- tryCatch(fread(cvf), error = function(e) NULL)
    if (!is.null(cv) && all(c("FG_num", "Year", "cv_index") %in% names(cv))) {
      cv <- as.data.frame(cv)[cv$FG_num == .fg_now, c("Year", "cv_index")]
      b <- merge(b, cv, by = "Year", all.x = TRUE)
      b$lo <- pmax(0, b$value * (1 - 1.96 * b$cv_index)); b$hi <- b$value * (1 + 1.96 * b$cv_index)
    }
  }
  ## One colour per series, one legend for both panels (patchwork collects it)
  ## show.legend = TRUE on every line/point layer and the same fixed scale in
  ## both panels make the two legends identical, so patchwork shows one
  cols <- c("Biomass" = "#0072B2", "Biomass without q" = "#56B4E9", "Catches" = "#D55E00", "Discards" = "#009E73")
  sc <- function(keys) ggplot2::scale_colour_manual(values = cols[keys], limits = keys, breaks = keys, drop = FALSE, name = NULL,
                                                    guide = ggplot2::guide_legend(override.aes = list(linewidth = 1.1, size = 2)))
  th <- wm_theme(base_size = 11) +
    ggplot2::theme(legend.position = "bottom", legend.text = ggplot2::element_text(size = 11),
                   plot.title = ggplot2::element_text(size = 12, face = "bold"),
                   plot.subtitle = ggplot2::element_text(size = 9, colour = "grey30"),
                   axis.title.y = ggplot2::element_text(size = 10), plot.margin = ggplot2::margin(4, 10, 4, 4))
  .ln <- function() list(ggplot2::geom_line(show.legend = TRUE, na.rm = TRUE), ggplot2::geom_point(size = 1.3, show.legend = TRUE, na.rm = TRUE))
  note_panel <- function(title, txt) ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 0, label = txt, size = 3.4, colour = "grey30", lineheight = 1.1) +
    ggplot2::labs(title = title) + ggplot2::theme_void(base_size = 11) + ggplot2::xlim(-1, 1) +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 12, face = "bold"))
  empty <- function(title) ggplot2::ggplot() + ggplot2::annotate("text", x = 0, y = 0, label = paste("No", tolower(title))) +
    ggplot2::labs(title = title) + ggplot2::theme_void(base_size = 11)
  ## Both panels relative to the Ecopath years (mean over them = 1, grey
  ## band), so biomass and catch trends read on the same scale; the
  ## absolute Ecopath values are in the subtitles. Without values in the
  ## Ecopath years, the first year with a value is the reference.
  e_all <- .ecopath_b(); r0 <- if (!is.null(e_all)) e_all[e_all$FG_num == .fg_now, ][1, ] else NULL
  base_yrs <- if (!is.null(r0) && nrow(r0) && is.finite(r0$y0)) seq(r0$y0, r0$y1) else integer(0)
  absolute <- identical(input$fg_explore_scale, "abs")
  ## Relative series start at 1 in the first Ecosim year, and that first
  ## year holds the Ecopath baseline (mean over the Ecopath years) - as in
  ## Ecosim_ts, where 01 sets the first year of each biomass series to the
  ## Ecopath B before scaling it. ref_first = TRUE (biomass): the series is
  ## already scaled that way, so its first value is the reference. Catches
  ## and discards (t/km2 in Ecosim_ts): the first year is replaced by their
  ## Ecopath-years mean, which becomes 1.
  .rel <- function(v, yr, ref_first = FALSE) {
    y1 <- min(yr)
    ref <- if (ref_first) v[yr == y1][1] else mean(v[yr %in% base_yrs & is.finite(v)])
    lab <- "Ecopath years"
    if (!is.finite(ref) || ref <= 0) { k <- which(is.finite(v) & v > 0)[1]; ref <- if (is.na(k)) NA_real_ else v[k]; lab <- if (is.na(k)) "" else paste("first year with a value,", yr[k]) }
    else if (!ref_first) v[yr == y1] <- ref
    list(x = v / ref, v = v, ref = ref, lab = lab)
  }
  p1 <- if (nrow(b)) {
    b$series <- "Biomass"
    rb <- .rel(b$value, b$Year, ref_first = TRUE); b$value <- rb$x
    if ("lo" %in% names(b)) { b$lo <- b$lo / rb$ref * 1; b$hi <- b$hi / rb$ref * 1 }
    ## absolute: the relative series x the Ecopath B (the Ecosim index is
    ## relative; its level is the Ecopath baseline). Not possible when B is
    ## left to Ecopath (EE) or the reference is not the Ecopath years.
    b_abs <- absolute && !is.null(r0) && nrow(r0) && is.finite(r0$B) && r0$B > 0 && rb$lab == "Ecopath years"
    if (b_abs) { b$value <- b$value * r0$B; if ("lo" %in% names(b)) { b$lo <- b$lo * r0$B; b$hi <- b$hi * r0$B } }
    ## Without catchability: the same series x (FG biomass without q / with
    ## q) of each year (fg_biomass_q_by_year.csv, 01), on the same scale
    ## (relative to the with-q Ecopath B, or t/km2), so the gap shows.
    bq <- .fg_q_year(.fg_now); has_noq <- FALSE; noq_txt <- NULL
    if (!is.null(bq) && any(bq$q_applies & abs(bq$ratio_without_over_with - 1) > 1e-9)) {
      bn <- merge(b[, c("Year", "value")], bq[, c("Year", "ratio_without_over_with")], by = "Year")
      bn$value <- bn$value * bn$ratio_without_over_with; bn$series <- "Biomass without q"
      b_plot <- rbind(b[, c("Year", "value", "series")], bn[, c("Year", "value", "series")]); has_noq <- TRUE
      e_r <- if (length(base_yrs)) mean(bq$ratio_without_over_with[bq$Year %in% base_yrs], na.rm = TRUE) else NA
      if (!is.null(r0) && nrow(r0) && is.finite(r0$B) && is.finite(e_r))
        noq_txt <- paste0("without q: ", .fmt_b(r0$B * e_r), " t/km\u00b2 (\u00d7", formatC(e_r, format = "g", digits = 3), ")")
    } else b_plot <- b[, c("Year", "value", "series")]
    if (is.null(bq)) noq_txt <- "without q: rerun 01 (fg_biomass_q_by_year.csv)"
    else if (!has_noq) noq_txt <- "q does not change this FG (not a MEDITS value, or q = 1)"
    p <- ggplot2::ggplot(b_plot, ggplot2::aes(Year, value, colour = series))
    if ("lo" %in% names(b) && any(!is.na(b$lo)))
      p <- p + ggplot2::geom_ribbon(data = b, ggplot2::aes(ymin = lo, ymax = hi), fill = cols[["Biomass"]], colour = NA, alpha = 0.2, na.rm = TRUE)
    e <- .ecopath_b(); r <- if (!is.null(e)) e[e$FG_num == .fg_now, ][1, ] else NULL
    sub <- if (!is.null(r) && nrow(r) && !is.na(r$FG_num))
      paste0("Ecopath B", if (!is.na(r$years)) paste0(" ", r$years), ": ",
             if (is.finite(r$B)) paste(.fmt_b(r$B), "t/km\u00b2") else if (is.finite(r$EE)) paste0("left to Ecopath (EE ", r$EE, ")") else "none") else NULL
    if (!is.null(r) && nrow(r) && is.finite(r$y0))   # the Ecopath baseline years
      p <- p + ggplot2::annotate("rect", xmin = r$y0 - 0.5, xmax = r$y1 + 0.5, ymin = -Inf, ymax = Inf, fill = "grey60", alpha = 0.15)
    if (absolute && !b_abs) sub <- paste0(sub, " - shown relative (no Ecopath B to scale to)")
    if (!is.null(noq_txt)) sub <- paste0(sub, "; ", noq_txt)
    p + ggplot2::geom_hline(yintercept = if (b_abs) r0$B else 1, colour = "grey70", linetype = "dashed") + .ln() + sc(if (has_noq) c("Biomass", "Biomass without q") else "Biomass") + th +
      ggplot2::labs(title = "Biomass", subtitle = if (is.null(sub)) "Point the mouse at a year: the species shares of the FG biomass" else paste0(sub, "\nPoint the mouse at a year: the species shares of the FG biomass"), x = NULL,
                    y = if (b_abs) "t/km\u00b2" else if (rb$lab == "Ecopath years") "Relative to Ecopath years (= 1)" else paste0("Relative to ", sub("^first year with a value, ", "", rb$lab), " (= 1)"))
  } else {
    .nm <- if (!is.null(.fg_list())) .fg_list()$FG_name[match(.fg_now, .fg_list()$FG_num)] else ""
    note_panel("Biomass", if (grepl("detritus|discard", .nm, ignore.case = TRUE))
      "Detritus group: no biomass series.\nEcosim does not fit detritus\nto a time series."
    else "No biomass series for this group.\nNo survey index, literature or\nstock-assessment trend was found,\nso Ecosim has no biomass series\nto fit for it. Its Ecopath B is below.")
  }
  ct <- d[d$type %in% c("Catches", "Discards"), ]
  p2 <- if (nrow(ct)) {
    ct$series <- ct$type
    refs <- character(0)
    for (tp in unique(ct$type)) {
      k <- ct$type == tp; rc <- .rel(ct$value[k], ct$Year[k]); ct$value[k] <- if (absolute) rc$v else rc$x
      refs <- c(refs, paste0(if (tp == "Catches") "C " else "Di ", .fmt_b(rc$ref), if (rc$lab != "Ecopath years" && nzchar(rc$lab)) paste0(" (", sub("^first year with a value, ", "", rc$lab), ")")))
    }
    pc <- ggplot2::ggplot(ct, ggplot2::aes(Year, value, colour = series))
    if (length(base_yrs)) pc <- pc + ggplot2::annotate("rect", xmin = min(base_yrs) - 0.5, xmax = max(base_yrs) + 0.5, ymin = -Inf, ymax = Inf, fill = "grey60", alpha = 0.15)
    (if (absolute) pc else pc + ggplot2::geom_hline(yintercept = 1, colour = "grey70", linetype = "dashed")) + .ln() +
      sc(intersect(c("Catches", "Discards"), unique(ct$type))) + th + ggplot2::labs(title = "Catches and discards",
                              subtitle = paste0("Ecopath years: ", paste(refs, collapse = ", "), " t/km\u00b2\nPoint the mouse at a year: the species in the catch or discards"), x = NULL,
                              y = if (absolute) "t/km\u00b2" else "Relative to Ecopath years (= 1)")
  } else note_panel("Catches and discards", "No catch or discards recorded\nfor this group in the data sources.")
  list(p1 = p1, p2 = p2, b = if (nrow(b)) b[, c("Year", "value")] else NULL,
       ct = if (nrow(ct)) as.data.frame(ct)[, c("Year", "value", "series")] else NULL, fg = .fg_now)
})
output$fg_explore_plot <- renderPlot(.fg_panels()$p1, res = 96)
output$fg_explore_plot_catch <- renderPlot(.fg_panels()$p2, res = 96)

## Species shares of an FG's biomass, for the hover box of the FG explorer.
## Per year: the survey species densities (species_density_regional_combined.csv,
## MEDITS + MEDIAS). Ecopath years, and years without a survey split: the
## Ecopath baseline composition (biomass_proportion_by_species_fg.csv, every
## source: surveys, literature, assessments).
.sp_year <- reactive({
  .ecosim_ts()
  f <- file.path(.out_dir, "biomass", "species_density_regional_combined.csv")
  if (is.na(.out_dir) || !file.exists(f)) return(NULL)
  x <- tryCatch(as.data.frame(fread(f)), error = function(e) NULL)
  if (is.null(x) || !all(c("Year", "FG_num", "ScientificName", "mean_density") %in% names(x))) return(NULL)
  ## 01 writes ";" separated, "," decimal: fread keeps "0,0037" as text
  if (!is.numeric(x$mean_density)) x$mean_density <- suppressWarnings(as.numeric(gsub(",", ".", x$mean_density, fixed = TRUE)))
  x
})
.sp_ecopath <- reactive({
  .ecosim_ts()
  f <- file.path(.out_dir, "biomass", "biomass_proportion_by_species_fg.csv")
  if (is.na(.out_dir) || !file.exists(f)) return(NULL)
  x <- tryCatch(as.data.frame(fread(f)), error = function(e) NULL)
  if (is.null(x) || !all(c("FG_num", "Species") %in% names(x))) return(NULL)
  x$w <- if ("Biomass_t_km2" %in% names(x)) suppressWarnings(as.numeric(x$Biomass_t_km2)) else NA_real_
  if ("prop_sp_fg" %in% names(x)) x$w[!is.finite(x$w)] <- suppressWarnings(as.numeric(x$prop_sp_fg[!is.finite(x$w)]))
  x
})
.fg_species_shares <- function(fg, yr) {
  e <- .ecopath_b(); r <- if (!is.null(e)) e[e$FG_num == fg, ][1, ] else NULL
  in_base <- !is.null(r) && nrow(r) && is.finite(r$y0) && yr >= r$y0 && yr <= r$y1
  sy <- .sp_year()
  if (!in_base && !is.null(sy)) {
    x <- sy[sy$FG_num == fg & sy$Year == yr & is.finite(sy$mean_density) & sy$mean_density > 0, ]
    if (nrow(x)) {
      x <- stats::aggregate(mean_density ~ ScientificName, x, sum)
      return(list(sp = x$ScientificName, w = x$mean_density, src = paste0("surveys ", yr, " (MEDITS + MEDIAS species only)")))
    }
  }
  se <- .sp_ecopath()
  if (!is.null(se)) {
    x <- se[se$FG_num == fg & is.finite(se$w) & se$w > 0, ]
    if (nrow(x)) {
      x <- stats::aggregate(w ~ Species, x, sum)
      return(list(sp = x$Species, w = x$w, src = paste0("Ecopath baseline", if (!is.null(r) && !is.na(r$years)) paste0(" ", r$years),
                                                          if (!in_base) paste0(" (no survey split for ", yr, ")") else "", ", all sources")))
    }
  }
  NULL
}
## Hover box: the shares (largest 10, then the rest) next to the mouse
.tip_box <- function(h, title, sh, empty = "No species split recorded for this FG.") {
  rows <- if (is.null(sh)) list(tags$div(class = "text-muted", empty)) else {
    o <- order(-sh$w); p <- sh$w[o] / sum(sh$w); sp <- sh$sp[o]
    k <- min(length(p), 10)
    c(lapply(seq_len(k), function(i) tags$div(tags$span(style = "display:inline-block; min-width:3.6em; text-align:right; margin-right:.5em; font-variant-numeric: tabular-nums;",
                                                            if (p[i] >= 0.001) sprintf("%.1f%%", 100 * p[i]) else "<0.1%"), tags$em(sp[i]))),
      if (length(p) > k) list(tags$div(class = "text-muted", sprintf("+ %d more: %.1f%%", length(p) - k, 100 * sum(p[-seq_len(k)])))),
      list(tags$div(class = "text-muted mt-1", style = "font-size:.75rem;", "Source: ", sh$src)))
  }
  left <- h$coords_css$x; top <- h$coords_css$y
  flip <- !is.null(h$range) && !is.null(h$range$right) && h$coords_img$x > (h$range$left + h$range$right) / 2
  tags$div(style = paste0("position:absolute; z-index:20; pointer-events:none; top:", top + 12, "px; ",
                          if (flip) paste0("right:calc(100% - ", left - 12, "px); ") else paste0("left:", left + 12, "px; "),
                          "background:rgba(255,255,255,.97); border:1px solid #9fb3c8; border-radius:6px; padding:.4rem .6rem; ",
                          "box-shadow:0 2px 8px rgba(16,42,67,.18); font-size:.8rem; max-width:340px; line-height:1.3;"),
    tags$strong(title), rows)
}
## the point under the mouse, else the point of that year
.hover_point <- function(d, h, extra = NULL) {
  if (is.null(h) || is.null(h$x) || is.null(d) || !nrow(d)) return(NULL)
  pt <- shiny::nearPoints(d, h, xvar = "Year", yvar = "value", threshold = 12, maxpoints = 1)
  if (!nrow(pt)) { pt <- d[d$Year == round(h$x), , drop = FALSE]; if (nrow(pt) > 1 && !is.null(h$y)) pt <- pt[which.min(abs(pt$value - h$y)), , drop = FALSE] }
  if (!nrow(pt)) NULL else pt[1, , drop = FALSE]
}
output$fg_explore_tip <- renderUI({
  h <- input$fg_explore_hover
  pn <- .fg_panels(); pt <- .hover_point(pn$b, h)
  if (is.null(pt)) return(NULL)
  yr <- pt$Year
  .tip_box(h, paste0(yr, ": species shares of the FG biomass"), .fg_species_shares(pn$fg, yr))
})

## Species mix of the catch and discards (catch_species_by_fg_year.csv, 02):
## STECF FDI (landings and discards by species, 2014+) where it has the FG
## and year, else GFCM landings (no discards by species: the discards are
## the catch x the fleet discard ratio, so they take the landings mix).
.sp_catch <- reactive({
  .ecosim_ts()
  f <- file.path(.out_dir, "fisheries", "catch_species_by_fg_year.csv")
  if (is.na(.out_dir) || !file.exists(f)) return(NULL)
  x <- tryCatch(as.data.frame(fread(f)), error = function(e) NULL)
  if (is.null(x) || !all(c("FG_num", "Year", "Species", "Landings_t", "source") %in% names(x))) NULL else x
})
.fg_catch_shares <- function(fg, yr, what = c("Catches", "Discards")) {
  what <- match.arg(what)
  x <- .sp_catch(); if (is.null(x)) return(NULL)
  x <- x[x$FG_num == fg & x$Year == yr, ]
  if (!nrow(x)) return(NULL)
  fdi <- x[x$source == "STECF FDI", ]
  if (what == "Discards" && nrow(fdi) && "Discards_t" %in% names(fdi) && sum(fdi$Discards_t, na.rm = TRUE) > 0) {
    d <- stats::aggregate(Discards_t ~ Species, fdi[is.finite(fdi$Discards_t) & fdi$Discards_t > 0, ], sum)
    return(list(sp = d$Species, w = d$Discards_t, src = paste0("STECF FDI discards ", yr, " (Spain, France, Italy)")))
  }
  use <- if (nrow(fdi) && sum(fdi$Landings_t, na.rm = TRUE) > 0) fdi else x[x$source == "GFCM", ]
  use <- use[is.finite(use$Landings_t) & use$Landings_t > 0, ]
  if (!nrow(use)) return(NULL)
  d <- stats::aggregate(Landings_t ~ Species, use, sum)
  src <- if (identical(use$source[1], "STECF FDI")) paste0("STECF FDI landings ", yr, " (Spain, France, Italy)") else paste0("GFCM landings ", yr, " (catch names as reported, NEI groups included)")
  if (what == "Discards") src <- paste0(src, "; no discards by species this year, so the discards are shown with the landings mix")
  list(sp = d$Species, w = d$Landings_t, src = src)
}
output$fg_explore_tip_catch <- renderUI({
  h <- input$fg_explore_hover_catch
  pn <- .fg_panels(); pt <- .hover_point(pn$ct, h)
  if (is.null(pt)) return(NULL)
  what <- if (identical(as.character(pt$series), "Discards")) "Discards" else "Catches"
  .tip_box(h, paste0(pt$Year, ": ", tolower(what), " by species"), .fg_catch_shares(pn$fg, pt$Year, what),
           empty = "No species detail for this FG and year.")
})

## --- FG explorer: species series --------------------------------------
## Survey species densities per year (species_density_regional_combined.csv,
## 01; ";" separator, "," decimal), for the species of the selected FG.
.num <- function(v) if (is.numeric(v)) v else suppressWarnings(as.numeric(gsub(",", ".", as.character(v), fixed = TRUE)))
.sp_series_fg <- reactive({
  sy <- .sp_year(); req(input$fg_explore)
  if (is.null(sy)) return(NULL)
  x <- sy[sy$FG_num == as.integer(input$fg_explore), c("Year", "ScientificName", "mean_density")]
  x$Year <- as.integer(.num(x$Year)); x$mean_density <- .num(x$mean_density)
  x <- x[is.finite(x$Year) & is.finite(x$mean_density), ]
  if (!nrow(x)) return(NULL)
  stats::aggregate(mean_density ~ Year + ScientificName, x, sum)
})
observeEvent(list(input$fg_explore, .sp_series_fg()), {
  x <- .sp_series_fg()
  if (is.null(x)) { updateSelectizeInput(session, "fg_explore_sp", choices = character(0), selected = character(0)); return() }
  tot <- sort(tapply(x$mean_density, x$ScientificName, mean), decreasing = TRUE)
  tot <- tot[tot > 0]
  updateSelectizeInput(session, "fg_explore_sp", choices = names(tot), selected = head(names(tot), 6))
}, ignoreNULL = FALSE)
.sp_panel <- reactive({
  x <- .sp_series_fg()
  validate(need(!is.null(x) && nrow(x), "No survey species series for this group (its biomass comes from other sources, or it is not sampled by MEDITS/MEDIAS)."))
  e <- .ecopath_b(); r0 <- if (!is.null(e)) e[e$FG_num == as.integer(input$fg_explore), ][1, ] else NULL
  band <- if (!is.null(r0) && nrow(r0) && is.finite(r0$y0))
    ggplot2::annotate("rect", xmin = r0$y0 - 0.5, xmax = r0$y1 + 0.5, ymin = -Inf, ymax = Inf, fill = "grey60", alpha = 0.15) else NULL
  th <- wm_theme(base_size = 11) +
    ggplot2::theme(legend.position = "right", legend.text = ggplot2::element_text(size = 10, face = "italic"),
                   plot.title = ggplot2::element_text(size = 12, face = "bold"), plot.subtitle = ggplot2::element_text(size = 9, colour = "grey30"))
  if (identical(input$fg_explore_sp_view, "share")) {
    ## every species of the group (no "Other"); legend in up to 3 columns,
    ## left out above 45 species (point the mouse at a year for the names)
    tot <- sort(tapply(x$mean_density, x$ScientificName, mean), decreasing = TRUE)
    spp <- names(tot[tot > 0])
    a <- x[x$ScientificName %in% spp, ]
    names(a)[names(a) == "ScientificName"] <- "sp"
    a$value <- a$mean_density / stats::ave(a$mean_density, a$Year, FUN = sum)
    a <- a[is.finite(a$value), ]
    a$sp <- factor(a$sp, levels = spp)
    pal <- grDevices::hcl.colors(max(length(spp), 2), "Dark 3")[seq_along(spp)]
    p <- ggplot2::ggplot(a, ggplot2::aes(Year, value, fill = sp)) + band +
      ggplot2::geom_area(position = "stack", colour = "white", linewidth = 0.15) +
      ggplot2::scale_y_continuous(labels = function(v) paste0(round(100 * v), "%")) +
      ggplot2::scale_fill_manual(values = pal, name = NULL,
                                 guide = if (length(spp) > 45) "none" else ggplot2::guide_legend(ncol = if (length(spp) > 30) 3 else if (length(spp) > 15) 2 else 1)) +
      th + ggplot2::theme(legend.key.size = ggplot2::unit(0.35, "cm"), legend.text = ggplot2::element_text(size = 8, face = "italic")) +
      ggplot2::labs(title = "Species shares of the group's survey biomass",
                    subtitle = paste0(length(spp), " species", if (length(spp) > 45) " (legend hidden)" else "", "; point the mouse at a year for the values"),
                    x = NULL, y = "Share")
    return(list(p = p, d = data.frame(Year = a$Year, value = a$value, series = as.character(a$sp), raw = a$mean_density), share = TRUE))
  }
  sel <- input$fg_explore_sp
  if (!length(sel)) { tot <- sort(tapply(x$mean_density, x$ScientificName, mean), decreasing = TRUE); sel <- head(names(tot), 6) }
  x <- x[x$ScientificName %in% sel, ]
  logy <- isTRUE(input$fg_explore_sp_log)
  if (logy) x <- x[x$mean_density > 0, ]
  validate(need(nrow(x) > 0, "No values above 0 for the selected species."))
  x$ScientificName <- factor(x$ScientificName, levels = sel)
  p <- ggplot2::ggplot(x, ggplot2::aes(Year, mean_density, colour = ScientificName)) + band +
    ggplot2::geom_line(na.rm = TRUE) + ggplot2::geom_point(size = 1.3, na.rm = TRUE) +
    ggplot2::scale_colour_manual(values = grDevices::hcl.colors(length(sel), "Dark 3"), name = NULL, drop = FALSE) +
    th + ggplot2::labs(title = "Species biomass", subtitle = paste0("Surveys (MEDITS, MEDIAS), with q", if (logy) "; log scale, years at 0 not shown" else "", "\nPoint the mouse at a year for the values"),
                       x = NULL, y = "t/km\u00b2")
  if (logy) p <- p + ggplot2::scale_y_log10(labels = if (exists("wm_lab_log")) wm_lab_log else ggplot2::waiver())
  list(p = p, d = data.frame(Year = x$Year, value = x$mean_density, series = as.character(x$ScientificName), raw = x$mean_density), share = FALSE)
})
output$fg_explore_sp_plot <- renderPlot(.sp_panel()$p, res = 96)
output$fg_explore_sp_tip <- renderUI({
  h <- input$fg_explore_sp_hover; pn <- .sp_panel()
  if (is.null(h) || is.null(h$x) || is.null(pn$d)) return(NULL)
  yr <- round(h$x); d <- pn$d[pn$d$Year == yr, ]
  if (!nrow(d)) return(NULL)
  d <- d[order(-d$raw), ]; tot <- sum(d$raw)
  rows <- lapply(seq_len(min(nrow(d), 20)), function(i) tags$div(
    tags$span(style = "display:inline-block; min-width:5.5em; text-align:right; margin-right:.5em; font-variant-numeric: tabular-nums;",
              .fmt_b(d$raw[i])),
    if (pn$share && tot > 0) tags$span(class = "text-muted", style = "margin-right:.4em;", sprintf("(%.1f%%)", 100 * d$raw[i] / tot)),
    if (d$series[i] == "Other") d$series[i] else tags$em(d$series[i])))
  left <- h$coords_css$x; top <- h$coords_css$y
  flip <- !is.null(h$range) && !is.null(h$range$right) && h$coords_img$x > (h$range$left + h$range$right) / 2
  tags$div(style = paste0("position:absolute; z-index:20; pointer-events:none; top:", top + 12, "px; ",
                          if (flip) paste0("right:calc(100% - ", left - 12, "px); ") else paste0("left:", left + 12, "px; "),
                          "background:rgba(255,255,255,.97); border:1px solid #9fb3c8; border-radius:6px; padding:.4rem .6rem; ",
                          "box-shadow:0 2px 8px rgba(16,42,67,.18); font-size:.8rem; max-width:340px; line-height:1.3;"),
    tags$strong(paste0(yr, ": t/km\u00b2 (with q)")), rows,
    if (nrow(d) > 20) tags$div(class = "text-muted", sprintf("+ %d more", nrow(d) - 20)))
})

## Species biomass with and without q, share of the FG (Food web card):
## fg_species_biomass_q.csv (01). Runs made before that file existed: the
## Ecopath species biomass (biomass_proportion_by_species_fg.csv) with q,
## and without q = B x q (catchability_q_by_species.csv) when q is known.
.or <- function(a, b) if (is.null(a)) b else a
.sp_q <- reactive({
  .ecosim_ts()
  if (is.na(.out_dir)) return(NULL)
  f <- file.path(.out_dir, "biomass", "fg_species_biomass_q.csv")
  if (file.exists(f)) {
    x <- tryCatch(as.data.frame(fread(f)), error = function(e) NULL)
    ## a run written with ";" and decimal comma: numbers come in as text
    if (!is.null(x)) for (cn in intersect(c("q", "B_with_q_t_km2", "B_without_q_t_km2", "prop_with_q", "prop_without_q",
                                            "survey_with_q_t_km2", "survey_without_q_t_km2"), names(x)))
      if (is.character(x[[cn]])) x[[cn]] <- suppressWarnings(as.numeric(sub(",", ".", x[[cn]], fixed = TRUE)))
    if (!is.null(x)) { attr(x, "approx") <- FALSE; return(x) }
  }
  fp <- file.path(.out_dir, "biomass", "biomass_proportion_by_species_fg.csv")
  if (!file.exists(fp)) return(NULL)
  x <- tryCatch(fread(fp), error = function(e) NULL)
  if (is.null(x) || !all(c("FG_num", "Species", "Biomass_t_km2") %in% names(x))) return(NULL)
  x <- x[, .(FG_num, FG_name, Species, B_with_q_t_km2 = Biomass_t_km2, prop_with_q = if ("prop_sp_fg" %in% names(x)) prop_sp_fg else NA_real_)]
  qf <- file.path(.out_dir, "biomass", "catchability_q_by_species.csv")
  qt <- if (file.exists(qf)) tryCatch(unique(fread(qf)[, .(FG_num, Species = ScientificName, q = q_resolved)], by = c("FG_num", "Species")), error = function(e) NULL) else NULL
  has_q <- !is.null(qt)
  if (has_q) x <- merge(x, qt, by = c("FG_num", "Species"), all.x = TRUE) else x[, q := NA_real_]
  x[, B_without_q_t_km2 := if (!has_q) NA_real_ else B_with_q_t_km2 * data.table::fifelse(is.finite(q), q, 1)]
  x[, prop_without_q := { t <- sum(B_without_q_t_km2, na.rm = TRUE); if (t > 0) B_without_q_t_km2 / t else NA_real_ }, by = FG_num]
  x <- as.data.frame(x[order(FG_num, -B_with_q_t_km2)])
  attr(x, "approx") <- TRUE; attr(x, "has_q") <- has_q
  x
})
observe({
  ft <- fg_table()
  x <- if (is.null(ft$error) && !is.null(ft$data)) { d <- data.table::as.data.table(ft$data); d <- d[!is.na(suppressWarnings(as.numeric(FG_number)))]
         data.frame(FG_num = as.numeric(d$FG_number), FG_name = d$FG_name) } else .sp_q()
  req(x)
  fgs <- unique(x[, c("FG_num", "FG_name")]); fgs <- fgs[!duplicated(fgs$FG_num), ]; fgs <- fgs[order(fgs$FG_num), ]
  cur <- isolate(input$fw_fg)
  ch <- c("All FGs" = "", stats::setNames(as.character(fgs$FG_num), paste(fgs$FG_num, "-", fgs$FG_name)))
  updateSelectInput(session, "fw_fg", choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else "")
})
output$fw_sp_table <- renderTable({
  x <- .sp_q()
  validate(need(!is.null(x), "No species biomass yet: run 01 biomass (the results of the run shown in Results are used)."))
  ## Species of the FG file that the last run does not have (added to the
  ## FG file after that run): listed with no biomass until 01 is rerun
  x$in_run <- TRUE
  ft <- fg_table()
  if (is.null(ft$error) && !is.null(ft$data)) {
    d <- data.table::as.data.table(ft$data)[, .(FG_num = suppressWarnings(as.numeric(FG_number)), FG_name, Species = trimws(species))]
    d <- unique(d[is.finite(FG_num) & nzchar(Species)], by = c("FG_num", "Species"))
    d <- d[!paste(FG_num, Species) %in% paste(x$FG_num, x$Species)]
    if (nrow(d)) {
      add <- as.data.frame(d); add$in_run <- FALSE
      for (cn in setdiff(names(x), names(add))) add[[cn]] <- NA
      x <- rbind(x, add[, names(x)])
      x <- x[order(x$FG_num), , drop = FALSE]
    }
  }
  if (nzchar(.or(input$fw_fg, ""))) x <- x[x$FG_num == as.numeric(input$fw_fg), , drop = FALSE]
  srch <- tolower(trimws(.or(input$fw_search, "")))
  if (nzchar(srch)) x <- x[grepl(srch, tolower(x$Species), fixed = TRUE) | grepl(srch, tolower(x$FG_name), fixed = TRUE), , drop = FALSE]
  validate(need(nrow(x) > 0, "No species match."))
  sig <- function(v) ifelse(is.finite(v), formatC(signif(v, 3), format = "g"), "")
  pct <- function(v) ifelse(is.finite(v), sprintf("%.1f%%", 100 * v), "")
  out <- data.frame(x$FG_num, x$FG_name, ifelse(x$in_run, x$Species, paste0(x$Species, " (not in the last run: rerun 01)")),
                    ifelse(is.finite(x$q), formatC(x$q, format = "g", digits = 3), ""),
                    sig(x$B_with_q_t_km2), sig(x$B_without_q_t_km2), pct(x$prop_with_q), pct(x$prop_without_q))
  names(out) <- c("FG", "FG name", "Species", "q", "B with q (t/km²)", "B without q (t/km²)", "B proportion with q", "B proportion without q")
  if (nzchar(.or(input$fw_fg, ""))) out <- out[, -(1:2)]
  out
}, striped = TRUE, spacing = "xs", width = "100%")
output$fw_sp_note <- renderUI({
  x <- .sp_q(); if (is.null(x) || !isTRUE(attr(x, "approx"))) return(NULL)
  tags$div(class = "alert alert-warning py-1 px-2 small mt-1",
    if (isTRUE(attr(x, "has_q"))) "This run was made before 01 wrote fg_species_biomass_q.csv: B without q here is B with q × q for every species (also for FGs whose B is not a MEDITS value). Rerun 01 for the exact values."
    else "This run has no catchability table (catchability_q_by_species.csv): only B with q is shown. Rerun 01 to get B without q.")
})
## The FG table (FG_SPECIES_FILE) with the biomass columns of the last run
output$dl_fw_sp <- downloadHandler(
  function() { f <- fg_path(); paste0(if (is.null(f) || is.na(f)) "FG_table" else tools::file_path_sans_ext(basename(f)), "_biomass_q.csv") },
  function(file) {
    x <- .sp_q(); f <- fg_path()
    fg <- if (!is.null(f) && !is.na(f) && file.exists(f)) tryCatch(fread(f), error = function(e) NULL) else NULL
    cols <- c("B_with_q_t_km2", "B_without_q_t_km2", "prop_with_q", "prop_without_q")
    if (is.null(x)) { fwrite(if (is.null(fg)) data.frame() else fg, file, sep = ";", dec = ",", quote = TRUE, bom = TRUE); return(invisible()) }
    b <- data.table::as.data.table(x)[, c("FG_num", "Species", if (!"q" %in% names(.or(fg, list()))) "q", cols), with = FALSE]
    if (!is.null(fg) && all(c("FG_number", "species") %in% names(fg))) {
      fg[, `.k` := paste(FG_number, trimws(species))]; b[, `.k` := paste(FG_num, Species)]
      out <- merge(fg, b[, c(".k", setdiff(names(b), c(".k", "FG_num", "Species"))), with = FALSE], by = ".k", all.x = TRUE, sort = FALSE)[, `.k` := NULL]
    } else { out <- data.table::as.data.table(x); data.table::setnames(out, c("FG_num", "Species"), c("FG_number", "species"), skip_absent = TRUE) }
    ## B proportions over the FG's species in this table: each species once
    ## per FG, shares = its B / sum of the FG's B, so they add up to 1 in
    ## every FG (species of the run's catalogue that are not in the FG file
    ## are left out of the sum; an FG whose species all have B = 0 gets an
    ## even split)
    if (all(c("FG_number", "species", "B_with_q_t_km2") %in% names(out))) {
      out[, `.sp` := trimws(species)]
      u <- unique(out[!is.na(FG_number) & nzchar(.sp), .(FG_number, .sp, Bw = B_with_q_t_km2, Bwo = B_without_q_t_km2)], by = c("FG_number", ".sp"))
      sh <- function(v) { v <- ifelse(is.finite(v) & v > 0, v, 0); if (sum(v) > 0) v / sum(v) else rep(1 / length(v), length(v)) }
      u[, `:=`(prop_with_q = sh(Bw), prop_without_q = if (all(is.na(Bwo))) NA_real_ else sh(Bwo)), by = FG_number]
      out[, c("prop_with_q", "prop_without_q") := NULL]
      out <- merge(out, u[, .(FG_number, .sp, prop_with_q, prop_without_q)], by = c("FG_number", ".sp"), all.x = TRUE, sort = FALSE)
      ## a species listed twice in the same FG: the share on its first row only
      out[duplicated(out[, .(FG_number, .sp)]), c("prop_with_q", "prop_without_q") := 0]
      out[, `.sp` := NULL]
      data.table::setorder(out, FG_number)
    }
    ## Ready to open in Excel: ";" and decimal comma for a computer set to
    ## Spanish/French/Italian, "," and decimal point for English (the
    ## "Decimal separator" choice of the EwE files in Results); UTF-8 with BOM
    euro <- !identical(input$ewe_dec, ".")
    fwrite(out, file, sep = if (euro) ";" else ",", dec = if (euro) "," else ".", quote = TRUE, bom = TRUE)
  })

## --- Survey hauls map (haul_density.rds, 01) --------------------------
## Each MEDITS haul with the density of the chosen FG (or one species), for
## one year or all; drawn by the Leaflet code in app_ui.R (message
## "wm_haul_map"). Colour: one log scale over all years of the selection.
.hd <- reactive({
  .ecosim_ts()
  f <- file.path(.out_dir, "biomass", "haul_density.rds")
  if (is.na(.out_dir) || !file.exists(f)) return(NULL)
  tryCatch(readRDS(f), error = function(e) NULL)
})
observe({
  h <- .hd(); req(h, nrow(h$sp))
  fgs <- unique(h$sp[, .(FG_num, FG_name)])[order(FG_num)]
  ch <- stats::setNames(as.character(fgs$FG_num), paste(fgs$FG_num, "-", fgs$FG_name))
  cur <- isolate(input$hm_fg)
  updateSelectInput(session, "hm_fg", choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else ch[1])
  yr <- range(h$hauls$Year, na.rm = TRUE); y0 <- isolate(input$hm_year)
  updateSliderInput(session, "hm_year", min = yr[1], max = yr[2], value = if (length(y0) == 2 && all(y0 >= yr[1] & y0 <= yr[2])) y0 else c(yr[1], yr[1]))
  dm <- ceiling(max(h$hauls$Depth, na.rm = TRUE) / 50) * 50
  updateSliderInput(session, "hm_depth", min = 0, max = dm, value = c(0, dm))
  updateSelectizeInput(session, "hm_gsa", choices = sort(unique(h$hauls$GSA)), selected = isolate(input$hm_gsa))
})
observeEvent(list(.hd(), input$hm_fg), {
  h <- .hd(); req(h, input$hm_fg)
  x <- h$sp[FG_num == as.numeric(input$hm_fg), .(B = sum(d)), by = ScientificName][order(-B)]
  updateSelectInput(session, "hm_sp", choices = c("All species of the FG" = "", stats::setNames(x$ScientificName, x$ScientificName)), selected = "")
})
.hm_sp_sel <- function() { v <- input$hm_sp; if (is.null(v)) "" else v }
## years shown: the slider's range (one year when both ends are the same), or every year
.hm_years <- function() {
  y <- suppressWarnings(as.numeric(input$hm_year)); if (isTRUE(input$hm_all_years) || !length(y) || anyNA(y)) return(c(-Inf, Inf))
  range(y)
}
.hm_years_lab <- function() { y <- .hm_years(); if (!is.finite(y[1])) "all years" else if (y[1] == y[2]) as.character(y[1]) else paste0(y[1], "-", y[2]) }
## hauls in the filter (depth, GSA) with the density of the selection, all years
.hm_data <- reactive({
  h <- .hd(); req(h, input$hm_fg)
  hl <- h$hauls
  if (!is.null(input$hm_depth)) hl <- hl[is.na(Depth) | (Depth >= input$hm_depth[1] & Depth <= input$hm_depth[2])]
  if (length(input$hm_gsa)) hl <- hl[GSA %in% as.numeric(input$hm_gsa)]
  sp <- h$sp[FG_num == as.numeric(input$hm_fg) & SampleID %in% hl$SampleID]
  if (nzchar(.hm_sp_sel())) sp <- sp[ScientificName == input$hm_sp]
  sp[, v := if (identical(input$hm_q, "raw")) d_raw else d]
  top <- sp[order(-v)][, .(dens = sum(v), top = paste0(head(sprintf("<em>%s</em> %s", ScientificName, formatC(signif(v, 3), format = "g")), 5), collapse = "<br>")), by = SampleID]
  out <- merge(hl, top, by = "SampleID", all.x = TRUE)
  out[is.na(dens), dens := 0]
  out
})
observe({
  x <- .hm_data(); req(nrow(x))
  yr <- .hm_years(); all_y <- yr[1] != yr[2]          # several years: hauls of every year in the range
  pos <- x$dens[x$dens > 0]
  vmax <- if (length(pos)) as.numeric(stats::quantile(pos, 0.99)) else 1
  vmin <- if (length(pos)) max(as.numeric(stats::quantile(pos, 0.02)), vmax / 1e4) else vmax / 100
  y <- x[Year >= yr[1] & Year <= yr[2]]
  if (!isTRUE(input$hm_zero)) y <- y[dens > 0]
  what <- if (nzchar(.hm_sp_sel())) paste0("<em>", input$hm_sp, "</em>")  # <em>: the legend styles <i> as a colour swatch else
    { f <- unique(.hd()$sp[FG_num == as.numeric(input$hm_fg), FG_name])[1]; f }
  qlab <- if (identical(input$hm_q, "raw")) "without q" else "with q"
  tip <- sprintf("<b>%s</b><br>%s &middot; GSA %s &middot; %s m<br>%s (%s): <b>%s t/km&sup2;</b>%s",
                 y$SampleID, y$Year, y$GSA, ifelse(is.na(y$Depth), "?", y$Depth), what, qlab,
                 formatC(signif(y$dens, 3), format = "g"),
                 ifelse(!nzchar(.hm_sp_sel()) & !is.na(y$top) & y$dens > 0, paste0("<br><span style='font-size:.85em'>", y$top, "</span>"), ""))
  session$sendCustomMessage("wm_haul_map", list(lat = y$Lat, lon = y$Lon, d = y$dens, tip = tip, vmin = vmin, vmax = vmax,
    label = paste0(what, ", ", .hm_years_lab(), " (t/km&sup2;, ", qlab, ")"), zero = isTRUE(input$hm_zero)))
})
output$hm_info <- renderUI({
  h <- .hd()
  if (is.null(h)) return(tags$div(class = "text-muted small mt-1", "No haul_density.rds yet: run 01 biomass."))
  x <- .hm_data(); req(nrow(x))
  yr <- .hm_years(); y <- x[Year >= yr[1] & Year <= yr[2]]
  tags$div(class = "small text-muted mt-1", sprintf("%s: %d hauls, %d with it (%.0f%%), mean %s t/km² per haul.",
           .hm_years_lab(), nrow(y), sum(y$dens > 0),
           if (nrow(y)) 100 * mean(y$dens > 0) else 0, formatC(signif(mean(y$dens), 3), format = "g")))
})
output$hm_trend <- renderPlot({
  x <- .hm_data(); req(nrow(x))
  tr <- x[, .(m = mean(dens), n = .N), by = Year][order(Year)]
  ggplot2::ggplot(tr, ggplot2::aes(Year, m)) +
    ggplot2::geom_line(colour = "#1b7f9e") + ggplot2::geom_point(colour = "#1b7f9e", size = 1.6) +
    { yr <- .hm_years(); if (is.finite(yr[1])) { if (yr[1] == yr[2]) ggplot2::geom_vline(xintercept = yr[1], colour = "#d1495b", linetype = "dashed") else
        ggplot2::annotate("rect", xmin = yr[1] - 0.5, xmax = yr[2] + 0.5, ymin = -Inf, ymax = Inf, fill = "#d1495b", alpha = 0.12) } } +
    ggplot2::labs(x = NULL, y = "t/km² per haul") + wm_theme(base_size = 11)
}, res = 96)

## --- Load a settings file (presets) -------------------------------------
## A settings .R from 'Download .R' (or written by hand) sets the inputs
## again. The file is NOT run: only its simple assignments are read
## (numbers, text, TRUE/FALSE, c(), a:b), so a file from someone else
## cannot execute code on this computer.
.read_settings <- function(path) {
  ex <- tryCatch(parse(path, keep.source = FALSE), error = function(e) NULL)
  if (is.null(ex)) return(NULL)
  safe <- function(e) {
    if (is.atomic(e)) return(TRUE)
    if (is.call(e)) return(as.character(e[[1]])[1] %in% c("c", ":", "-", "(") && all(vapply(as.list(e)[-1], safe, logical(1))))
    FALSE
  }
  out <- list()
  for (e in ex) {
    if (!is.call(e) || !as.character(e[[1]]) %in% c("<-", "=") || !is.name(e[[2]]) || !safe(e[[3]])) next
    out[[as.character(e[[2]])]] <- eval(e[[3]], baseenv())
  }
  out
}
observeEvent(input$settings_upload, {
  s <- .read_settings(input$settings_upload$datapath)
  if (is.null(s) || !length(s)) {
    showNotification("No settings found in that file (it must be an .R settings file, e.g. from 'Download .R').", type = "error"); return()
  }
  rng <- function(v) c(min(v), max(v))
  used <- character(0); u <- function(k) used <<- c(used, k)
  if (!is.null(s$YEAR_ECOPATH)) { updateSliderInput(session, "ecopath_years", value = rng(s$YEAR_ECOPATH)); u("YEAR_ECOPATH") }
  if (!is.null(s$TS_YEARS))     { updateSliderInput(session, "ts_years", value = rng(s$TS_YEARS)); u("TS_YEARS") }
  sw <- c(STRATA = "strata", DROP_OUTLIERS = "drop_outliers", NORMALIZE_TS = "normalize_ts", APPLY_CATCHABILITY = "catch_q",
          ECOSIM_DROP_OUTLIERS = "ecosim_drop_outliers")
  for (k in names(sw)) if (is.logical(s[[k]])) { updateCheckboxInput(session, sw[[k]], value = isTRUE(s[[k]])); u(k) }
  if (!is.null(s$ECOPATH_B_FILL_MODE)) { updateCheckboxInput(session, "fill_b", value = identical(s$ECOPATH_B_FILL_MODE, "window_mean")); u("ECOPATH_B_FILL_MODE") }
  if (!is.null(s$ECOPATH_B_FILL_YEARS)) { updateSliderInput(session, "fill_years", value = rng(s$ECOPATH_B_FILL_YEARS)); u("ECOPATH_B_FILL_YEARS") }
  ## HIGH_F_B_FIX: no longer a choice (high F is reported only)
  if (!is.null(s$SMALL_PELAGIC_SOURCE)) { updateSelectInput(session, "sp_src", selected = s$SMALL_PELAGIC_SOURCE); u("SMALL_PELAGIC_SOURCE") }
  if (!is.null(s$PHYTO_SOURCE)) { updateSelectInput(session, "phyto_src", selected = s$PHYTO_SOURCE); u("PHYTO_SOURCE") }
  if (!is.null(s$ENV_SCENARIOS)) { updateCheckboxGroupInput(session, "env_scen", selected = as.character(s$ENV_SCENARIOS)); u("ENV_SCENARIOS") }
  if (!is.null(s$ENV_SCEN_END)) { updateNumericInput(session, "env_scen_end", value = as.integer(s$ENV_SCEN_END)); u("ENV_SCEN_END") }
  if (!is.null(s$EWE_MODEL_NAME)) { updateTextInput(session, "ewe_model", value = s$EWE_MODEL_NAME); u("EWE_MODEL_NAME") }
  if (!is.null(s$EWE_DECIMAL))    { updateRadioButtons(session, "ewe_dec", selected = s$EWE_DECIMAL); u("EWE_DECIMAL") }
  if (!is.null(s$EWE_EXPORT_FORMAT)) u("EWE_EXPORT_FORMAT")
  if (!is.null(s$RUN_STEPS))    { updateCheckboxGroupInput(session, "steps_chk", selected = as.character(s$RUN_STEPS)); u("RUN_STEPS") }
  if (identical(s$AREA_MODE, "custom")) {
    updateRadioButtons(session, "area_mode", selected = "custom"); u("AREA_MODE")
    if (!is.null(s$AREA_NAME)) { updateTextInput(session, "area_name", value = s$AREA_NAME); u("AREA_NAME") }
    if (!is.null(s$CUSTOM_AREA_TYPE)) { updateRadioButtons(session, "custom_type", selected = s$CUSTOM_AREA_TYPE); u("CUSTOM_AREA_TYPE") }
    b <- s$CUSTOM_BBOX
    if (length(b) == 4) {
      if (is.null(names(b))) names(b) <- c("xmin", "xmax", "ymin", "ymax")
      for (k in c("xmin", "xmax", "ymin", "ymax")) updateNumericInput(session, paste0("bbox_", k), value = unname(b[[k]]))
      u("CUSTOM_BBOX")
    }
  } else {
    if (!is.null(s$MODEL_GSAS) || !is.null(s$AREA_MODE)) updateRadioButtons(session, "area_mode", selected = "westmed")
    if (!is.null(s$MODEL_GSAS)) { updateCheckboxGroupInput(session, "gsas", selected = as.character(s$MODEL_GSAS)); u("MODEL_GSAS") }
    if (!is.null(s$MODEL_AREA_BASIS)) { updateRadioButtons(session, "basis", selected = s$MODEL_AREA_BASIS); u("MODEL_AREA_BASIS") }
  }
  skipped <- setdiff(names(s), c(used, "CLEAN_START"))
  showNotification(HTML(paste0("Settings loaded: ", paste(used, collapse = ", "),
                               if (length(skipped)) paste0("<br>Not set on the page (set them in the R console): ", paste(skipped, collapse = ", ")),
                               if (!is.null(s$CUSTOM_SHAPEFILE_PATH)) "<br>Upload the region file again (a shapefile path cannot be loaded).")),
                   type = "message", duration = 12)
})

## --- Which run's results to show -------------------------------------------
## Every output folder with a workbook: the main one (default inputs) and
## each out_dir/runs/<name>. Newest first.
.run_folders <- function() {
  if (is.na(.base_out)) return(character(0))
  d <- unname(c(.base_out, list.dirs(file.path(.base_out, "runs"), recursive = FALSE)))
  d <- d[file.exists(file.path(d, "ecopath_ecosim_inputs.xlsx")) | dir.exists(file.path(d, "plots"))]
  if (!length(d)) return(character(0))
  mt <- vapply(d, function(x) { f <- file.path(x, "ecopath_ecosim_inputs.xlsx"); as.numeric(if (file.exists(f)) file.mtime(f) else file.mtime(x)) }, 0, USE.NAMES = FALSE)
  o <- order(-mt); d <- d[o]; mt <- mt[o]
  stats::setNames(d, paste0(vapply(d, .run_label, ""), " - ", format(as.POSIXct(mt, origin = "1970-01-01"), "%d %b %H:%M")))
}
observe({
  last_finished()
  ch <- .run_folders()
  sel <- isolate(.results_dir())
  if (length(ch) && !sel %in% ch) sel <- ch[[1]]
  updateSelectInput(session, "results_run", choices = ch, selected = sel)
  if (length(ch) && !identical(sel, isolate(.results_dir()))) .results_dir(sel)
})
observeEvent(input$results_run, {
  if (!nzchar(input$results_run) || identical(input$results_run, .results_dir())) return()
  .results_dir(input$results_run); last_finished(Sys.time())
}, ignoreInit = TRUE)
output$results_run_note <- renderUI({
  last_finished(); want <- .inputs_run_dir(); shown <- .results_dir()
  if (identical(normalizePath(want, mustWork = FALSE), normalizePath(shown, mustWork = FALSE))) return(NULL)
  tags$div(class = "wm-help", "The inputs set above would write to ", tags$code(.run_label(want)),
           if (!want %in% .run_folders()) " (no results there yet)" else "", "; shown here: ", tags$code(.run_label(shown)), ".")
})


## --- Templates: the FG table and the catchability table ---------------------
## The FG table shown in card 2 (the selected pCloud file or the uploaded
## one) and the default catchability table, to edit and upload back.
.catch_default <- if (!is.na(.pcloud_dir)) file.path(.pcloud_dir, "data", "Complementary data",
                                                     "catchability_factors_ecotrans_medits_2021_spp.csv") else NA_character_
output$dl_fg_template <- downloadHandler(
  filename = function() { f <- fg_path(); if (is.null(f) || is.na(f)) "FG_table_template.csv" else basename(f) },
  content = function(file) {
    f <- fg_path()
    if (is.null(f) || is.na(f) || !file.exists(f)) stop("FG table not found - is pCloud Drive running?")
    ## with a q column: the file's own q where filled in, else the q the
    ## last run used for that species (catchability_q_by_species.csv)
    x <- tryCatch(fread(f), error = function(e) NULL)
    qf <- file.path(.inputs_run_dir(), "biomass", "catchability_q_by_species.csv")
    if (!is.null(x) && file.exists(qf) && "species" %in% names(x)) {
      qs <- unique(fread(qf)[, .(species = ScientificName, q_run = q_resolved)], by = "species")
      if (!"q" %in% names(x)) x[, q := NA_real_]
      x[, q := suppressWarnings(as.numeric(q))]
      x[, q_run := qs$q_run[match(trimws(species), qs$species)]]
      x[is.na(q), q := q_run][, q_run := NULL]
      fwrite(x, file, sep = ";", dec = ",", quote = TRUE, bom = TRUE)
    } else file.copy(f, file)
  })
output$dl_catch_template <- downloadHandler(
  filename = function() basename(.catch_default),
  content = function(file) {
    if (is.na(.catch_default) || !file.exists(.catch_default)) stop("Default catchability table not found in the pCloud data folder.")
    file.copy(.catch_default, file)
  })


## --- Other EwE models of the Western Mediterranean (lib_ewe_model_inventory.R) ---
source(file.path(.git_dir, "WMed-EwEbuilder", "lib_ewe_model_inventory.R"), local = TRUE)
.models_inv <- reactive({
  d <- .results_dir(); if (is.na(d) || !dir.exists(d)) return(NULL)
  tryCatch(ewe_model_inventory(d, .git_dir), error = function(e) { message("[models] ", conditionMessage(e)); NULL })
})
output$mod_info <- renderUI({ x <- .models_inv()
  if (is.null(x) || !nrow(x)) return(tags$div(class = "wm-help", "No list yet: run 03 (P/B and Q/B with EcoBase) once, it saves the EcoBase list."))
  n <- table(factor(x$status, levels = c("Data read", "Shared, not read yet", "Not shared", "Not in EcoBase")))
  tags$p(sprintf("%d models: %d with data read, %d shared but not read yet, %d in EcoBase but not shared, %d published but not in EcoBase.",
                 nrow(x), n[[1]], n[[2]], n[[3]], n[[4]])) })
output$mod_table <- renderUI({ x <- .models_inv(); if (is.null(x) || !nrow(x)) return(NULL)
  x <- x[status %in% input$mod_status]; if (!nrow(x)) return(NULL)
  col <- c("Data read" = "#d9f0dd", "Shared, not read yet" = "#fff3cd", "Not shared" = "#f8d7da", "Not in EcoBase" = "#e7e9ee")
  num <- function(v) ifelse(is.na(v), "", as.character(v))
  link <- function(doi, ref) if (!is.na(doi) && nzchar(doi)) tags$a(href = if (grepl("^http", doi)) doi else paste0("https://doi.org/", doi), target = "_blank", ref) else ref
  hdr <- c("Status", "Model", "Year(s)", "Country", "Ecosim / Ecospace", "Groups", "Read: B / P/B / Q/B / diet", "FGs using its P/B, Q/B", "Reference", "Contact")
  tags$div(style = "max-height: 560px; overflow: auto;",
    tags$table(class = "table table-sm", style = "font-size: .85rem;",
      tags$thead(tags$tr(lapply(hdr, tags$th))),
      tags$tbody(lapply(seq_len(nrow(x)), function(i) { r <- x[i]
        tags$tr(style = paste0("background:", col[[as.character(r$status)]]),
          tags$td(as.character(r$status)), tags$td(tags$strong(r$model)), tags$td(r$period), tags$td(r$country),
          tags$td(paste(c(if (isTRUE(r$ecosim)) "Ecosim", if (isTRUE(r$ecospace)) "Ecospace"), collapse = ", ")),
          tags$td(num(r$groups)),
          tags$td(if (identical(as.character(r$status), "Data read")) sprintf("%s / %s / %s / %s", num(r$with_B), num(r$with_PB), num(r$with_QB), num(r$with_diet)) else ""),
          tags$td(if (r$FGs_using_its_PB_QB > 0) r$FGs_using_its_PB_QB else ""),
          tags$td(link(r$doi, substr(ifelse(is.na(r$reference), "", r$reference), 1, 220)), if (!is.null(r$note) && !is.na(r$note) && nzchar(r$note)) tags$div(class = "wm-help", r$note)),
          tags$td(ifelse(is.na(r$contact), "", r$contact))) })))) })
output$dl_models <- downloadHandler(
  filename = function() "ewe_models_western_mediterranean.csv",
  content = function(file) { x <- .models_inv(); if (is.null(x)) x <- data.table(); fwrite(x, file, sep = ";", dec = ",", bom = TRUE) })

## --- Ecospace inputs of EwE models (card "Ecospace inputs of EwE models") ---
## The ESRI ASCII maps (.asc) of each model: the grids of this page (05b, in
## environment/ecospace_drivers/), the EwERunner models (ewe_models/)
## and the model folders next to the output folder (models/: folders of
## your EwE models with their Ecospace maps). A folder of maps = one layer;
## its files, sorted by name, are its time steps. Each map is checked
## against the model's depth map: same grid (rows, columns, corner, cell
## size) and same land cells.
.mi_sources <- reactive({
  run_state(); od <- .inputs_run_dir(); if (is.na(od) || !dir.exists(od)) return(NULL)
  s <- list()
  for (g in list.dirs(file.path(od, "environment", "ecospace_drivers"), recursive = FALSE)) s[[paste0("This page's grid: ", basename(g))]] <- g
  for (m in list.dirs(file.path(od, "ewe_models"), recursive = FALSE)) s[[paste0("EwERunner: ", basename(m))]] <- m
  for (m in list.dirs(file.path(dirname(normalizePath(od)), "models"), recursive = FALSE)) s[[paste0("Model folder: ", basename(m))]] <- m
  s[vapply(s, function(d) length(list.files(d, "\\.asc$", recursive = TRUE, ignore.case = TRUE)) > 0, logical(1))]
})
.mi_layers <- reactive({
  d <- input$mi_src; req(d, nzchar(d), dir.exists(d))
  f <- list.files(d, "\\.asc$", recursive = TRUE, ignore.case = TRUE)
  ## a folder whose file names differ only by numbers (sst_1995_01, sst_1995_02...) is one layer in time;
  ## any other map (depth, mud, MPA...) is a layer of its own
  key <- paste(dirname(f), gsub("[0-9]+", "#", basename(f)), sep = "|")
  n <- as.integer(table(key)[key])
  single <- f[n == 1]
  tk <- unique(key[n > 1]); tv <- sub("\\|", "/", tk)                       # value: folder/name pattern with # for the numbers
  lay <- c(stats::setNames(single, single),
           stats::setNames(tv, paste0(gsub("#", "*", tv, fixed = TRUE), "  (", as.integer(table(key)[tk]), " maps in time)")))
  lay[order(names(lay))]
})
observe({ s <- .mi_sources(); cur <- isolate(input$mi_src)
  updateSelectInput(session, "mi_src", choices = if (length(s)) s else c("(no Ecospace maps found)" = ""),
                    selected = if (!is.null(cur) && cur %in% unlist(s)) cur else if (length(s)) s[[1]] else "") })
observe({ l <- .mi_layers(); updateSelectizeInput(session, "mi_layer", choices = l, selected = l[1]) })
.mi_files <- reactive({ d <- input$mi_src; l <- input$mi_layer; req(d, l, nzchar(l))
  if (!grepl("#", l, fixed = TRUE)) return(file.path(d, l))
  ff <- list.files(file.path(d, dirname(l)), "\\.asc$", full.names = TRUE, ignore.case = TRUE)
  sort(ff[gsub("[0-9]+", "#", basename(ff)) == basename(l)]) })
output$mi_slider <- renderUI({ f <- .mi_files(); if (length(f) < 2) return(NULL)
  sliderInput("mi_step", NULL, min = 1, max = length(f), value = 1, step = 1, width = "100%", ticks = FALSE,
              animate = animationOptions(interval = 900)) })
.mi_file <- reactive({ f <- .mi_files(); i <- input$mi_step; if (is.null(i) || i > length(f)) i <- 1; f[i] })
.mi_head <- function(f) { h <- readLines(f, n = 6, warn = FALSE); k <- tolower(sub("\\s.*$", "", trimws(h))); v <- sub("^\\S+\\s+", "", trimws(h))
  stats::setNames(as.list(v[k %in% c("ncols", "nrows", "xllcorner", "yllcorner", "xllcenter", "yllcenter", "cellsize", "nodata_value")]), k[k %in% c("ncols", "nrows", "xllcorner", "yllcorner", "xllcenter", "yllcenter", "cellsize", "nodata_value")]) }
.mi_base <- reactive({ d <- input$mi_src; req(d)
  f <- list.files(d, "^(depth|depth_used|base|basemap)[^/]*\\.asc$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (length(f)) f[order(nchar(f))][1] else NA_character_ })
.mi_raster <- function(f) { r <- terra::rast(f); if (is.na(terra::crs(r)) || !nzchar(terra::crs(r))) terra::crs(r) <- "EPSG:4326"; r }
output$mi_info <- renderUI({
  f <- .mi_file(); req(file.exists(f)); h <- .mi_head(f); r <- .mi_raster(f); v <- terra::values(r, mat = FALSE)
  b <- .mi_base(); same <- NULL
  if (!is.na(b) && normalizePath(b) != normalizePath(f)) {
    hb <- .mi_head(b); rb <- .mi_raster(b); vb <- terra::values(rb, mat = FALSE)
    grid_ok <- isTRUE(all.equal(as.numeric(unlist(h[c("ncols", "nrows", "cellsize")])), as.numeric(unlist(hb[c("ncols", "nrows", "cellsize")])), tolerance = 1e-6)) &&
               isTRUE(all.equal(as.vector(terra::ext(r)), as.vector(terra::ext(rb)), tolerance = 1e-6))
    sea <- is.finite(vb) & vb > 0                                    # water cells of the depth map (0 or missing = land)
    mask_ok <- grid_ok && all(is.finite(v[sea])) && all(!is.finite(v[!sea]) | v[!sea] == 0)   # values at every sea cell; land missing or 0
    same <- tags$li(if (grid_ok) "\u2714 same grid as the depth map" else tags$span(class = "text-danger", "\u2716 not the grid of the depth map (", basename(b), "): Ecospace needs every map on the base map's grid"),
                    if (grid_ok) { if (mask_ok) "; same water cells" else tags$span(class = "text-warning", "; water cells differ from the depth map (gaps at sea, or values other than 0 on land)") })
  }
  tags$ul(class = "small mb-1",
    tags$li(tags$code(sub(paste0("^", input$mi_src, "/?"), "", f))),
    tags$li(sprintf("%s columns \u00d7 %s rows, cell %s, lower-left corner %s, %s; missing value %s",
                    h$ncols, h$nrows, h$cellsize, h$xllcorner %||% h$xllcenter, h$yllcorner %||% h$yllcenter, h$nodata_value %||% "(not set)")),
    tags$li(sprintf("%d cells with values; min %s, median %s, max %s", sum(is.finite(v)),
                    format(signif(min(v, na.rm = TRUE), 3)), format(signif(stats::median(v, na.rm = TRUE), 3)), format(signif(max(v, na.rm = TRUE), 3)))),
    same)
})
`%||%` <- function(a, b) if (is.null(a)) b else a
.mi_plot <- reactive({
  f <- .mi_file(); req(file.exists(f)); r <- .mi_raster(f); d <- .esp_df(r)
  b <- .mi_base(); dep <- if (!is.na(b)) tryCatch(.mi_raster(b), error = function(e) r) else r
  if (!isTRUE(all.equal(as.vector(terra::ext(dep)), as.vector(terra::ext(r)), tolerance = 1e-6))) dep <- r
  if (identical(dim(dep), dim(r)) && !identical(dep, r)) { r <- terra::mask(r, dep, maskvalues = c(NA, 0)); d <- .esp_df(r) }   # land of the depth map (0) not drawn
  else if (grepl("depth", basename(f), ignore.case = TRUE)) { r <- terra::ifel(r > 0, r, NA); d <- .esp_df(r) }
  nm <- tolower(basename(f)); v <- if (grepl("depth", nm)) "depth" else if (grepl("temp|sst|sbt|thetao", nm)) "temp" else if (grepl("sal|sss|so_", nm)) "sal_surf" else "hab"
  lim <- if (nrow(d)) stats::quantile(d$value, c(0.01, 0.99), names = FALSE) else c(0, 1); if (lim[1] == lim[2]) lim <- lim + c(-1, 1) * max(abs(lim[1]) * 0.01, 1e-6)
  .esp_gg(d, dep, .esp_fill(v, lim = lim, name = NULL)) + ggplot2::labs(title = sub("\\.asc$", "", basename(f), ignore.case = TRUE),
    caption = paste0(names(which(unlist(.mi_sources()) == input$mi_src))[1], " | colours: 1st-99th percentile of the cells"))
})
output$mi_plot <- renderPlot(.mi_plot(), res = 96, height = function() { r <- tryCatch(.mi_raster(.mi_file()), error = function(e) NULL)
  w <- session$clientData$output_mi_plot_width %||% 900; if (is.null(r)) 400 else min(900, max(300, w * terra::nrow(r) / terra::ncol(r) + 120)) })
output$dl_mi_asc <- downloadHandler(function() basename(.mi_file()), function(file) file.copy(.mi_file(), file))
