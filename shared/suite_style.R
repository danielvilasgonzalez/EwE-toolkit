## EwE tool suite - the look shared by the apps. This file: shared/suite_style.R
## =================================================================
## suite_style.R
## Created by: Daniel Vilas
##
## The look of WMed-EwEbuilder for the other apps of the suite: the logo
## bar at the top (app logo, GitHub, iMARES), cards with a gradient header,
## step number and icon, a navigation bar in the app's colour, rounded
## buttons and inputs. Each app has its own colour ramp:
##   WMed-EwEbuilder  blue    DietMiner  teal    EwERunner  indigo
##   DiagnosEwE  amber    MSEwE  green
## The logos and icons are in WMed-EwEbuilder/images/ (<app>_logo.png, <app>_icon.png).
##
##   suite_page_parts(app, repo)  favicon, styles and the logo bar
##   suite_card(title, ..., step, icon)   a card like the builder's
##   suite_brand(app, label)      the icon and name in the navigation bar
##   suite_theme(app)             bslib theme (Bootswatch cosmo, the app's colour)
## =================================================================

SUITE_GITHUB <- "https://github.com/danielvilasgonzalez/EwE-toolkit"
SUITE_IMARES <- "https://icm.csic.es/en/research-group/imares-integrated-marine-ecosystem-assessments"
SUITE_PALETTE <- list(
  wmed_ewebuilder = c(dark = "#0b4f6c", mid = "#1b7f9e", light = "#5aa0d8", pale = "#cfe6f7"),
  dietminer       = c(dark = "#0b5d55", mid = "#178a7b", light = "#3fb3a0", pale = "#d4efe8"),
  ewerunner  = c(dark = "#283a8c", mid = "#3f56b5", light = "#6f86d6", pale = "#dde3f7"),
  diagnosewe        = c(dark = "#7a3e0c", mid = "#b45f13", light = "#e39a45", pale = "#fbe7cf"),
  msewe             = c(dark = "#2e6b1f", mid = "#4a9a2f", light = "#86c35a", pale = "#e3f2d6"))
SUITE_APPS <- c(wmed_ewebuilder = "WMed-EwEbuilder", dietminer = "DietMiner", ewerunner = "EwERunner", diagnosewe = "DiagnosEwE", msewe = "MSEwE")

## logos and icons served at suite-img/ (WMed-EwEbuilder/images of the repository)
suite_resources <- function(repo) {
  d <- file.path(repo, "WMed-EwEbuilder", "images")
  if (dir.exists(d)) shiny::addResourcePath("suite-img", d)
  dir.exists(d)
}

suite_theme <- function(app) {
  p <- SUITE_PALETTE[[app]]
  bslib::bs_theme(version = 5, bootswatch = "cosmo", primary = p[["dark"]], success = p[["mid"]], info = p[["light"]])
}

suite_css <- function(app) {
  p <- SUITE_PALETTE[[app]]; d <- p[["dark"]]; m <- p[["mid"]]; l <- p[["light"]]; pa <- p[["pale"]]
  sprintf("
  body { background: #f3f6f8; }
  .navbar { background: linear-gradient(90deg, %1$s 0%%, %2$s 100%%) !important; box-shadow: 0 2px 10px rgba(16,42,67,.18); }
  .navbar .navbar-brand { display: flex; align-items: center; gap: .55rem; font-weight: 700; letter-spacing: .2px; }
  .navbar .navbar-brand img { height: 30px; background: #fff; border-radius: 7px; padding: 2px 4px; }
  .navbar .nav-link { color: rgba(255,255,255,.86) !important; font-weight: 600; border-radius: 2rem;
                      padding: .32rem .95rem !important; margin: .15rem .12rem; transition: background .15s; }
  .navbar .nav-link:hover { background: rgba(255,255,255,.12); }
  .navbar .nav-link.active { background: rgba(255,255,255,.24); color: #fff !important; }
  .wm-tabstep { display: inline-flex; align-items: center; justify-content: center; width: 1.35rem; height: 1.35rem;
                border-radius: 50%%; background: rgba(255,255,255,.25); font-size: .78rem; margin-right: .35rem; }
  .wm-banner { display: flex; justify-content: space-between; align-items: center; gap: 1.2rem; flex-wrap: wrap;
               background: #fff; border-radius: 14px; box-shadow: 0 2px 12px rgba(16,42,67,.08);
               padding: .55rem 1.2rem; margin: .2rem 0 1.1rem; }
  .wm-banner img.wm-logo { height: 132px; width: auto; max-width: 100%%; }
  .wm-banner img.wm-imares { height: 60px; width: auto; }
  table.dataTable tbody tr > td { box-shadow: none !important; }               /* let row colours (formatStyle target = row) show through Bootstrap 5 */
  table.dataTable td.dt-nowrap, table.dataTable th.dt-nowrap { white-space: nowrap; }
  .wm-banner .wm-right { display: flex; align-items: center; gap: 1rem; flex-wrap: wrap; }
  .wm-gh { display: flex; align-items: center; gap: .45rem; padding: .35rem .8rem; border: 1px solid #d0d7de; border-radius: 2rem;
           color: #24292f !important; text-decoration: none; font-weight: 600; font-size: .88rem; white-space: nowrap; }
  .wm-gh:hover { background: #f6f8fa; }
  .wm-suite { font-size: .8rem; color: #6c757d; }
  .wm-suite b { color: %1$s; }
  .wm-card { border: 0; border-radius: 14px; box-shadow: 0 2px 12px rgba(16,42,67,.10); overflow: hidden; margin-bottom: 1rem; background: #fff; }
  .wm-card-header { background: linear-gradient(90deg, %1$s 0%%, %2$s 100%%); color: #fff; font-weight: 600; font-size: 1.05rem;
                    display: flex; align-items: center; gap: .55rem; border: 0; padding: .65rem 1rem; }
  .wm-step { background: rgba(255,255,255,.22); border-radius: 50%%; width: 1.7rem; height: 1.7rem; flex: none;
             display: inline-flex; align-items: center; justify-content: center; font-size: .9rem; }
  .wm-icon { font-size: 1.1rem; }
  .wm-help, .text-muted.small { font-size: .82rem; color: #6c757d; }
  .btn { border-radius: 2rem; font-weight: 600; padding-left: 1rem; padding-right: 1rem; }
  .btn-primary, .btn-success { border: 0; }
  .btn-success { background: %2$s; } .btn-success:hover { background: %1$s; }
  .btn-outline-secondary { border-color: #ced4da; }
  .btn-default, .btn-secondary { background: #fff; color: %1$s; border: 1px solid #c9d3dc; }
  .btn-default:hover, .btn-secondary:hover, .btn-default:focus { background: %4$s; color: %1$s; border-color: %3$s; }
  .form-control, .form-select, .selectize-input { border-radius: .55rem !important; }
  .form-label, label.control-label { font-weight: 600; font-size: .9rem; color: #33424f; }
  .bslib-card, .card.bslib-card { border: 0; border-radius: 14px; box-shadow: 0 2px 12px rgba(16,42,67,.10); }
  .bslib-card .card-header { background: %4$s; color: %1$s; font-weight: 600; border: 0; }
  .bslib-card .nav-link.active { color: %1$s !important; font-weight: 600; }
  table.dataTable thead th { background: %4$s; color: %1$s; border-bottom: 0 !important; }
  table.dataTable tbody tr.selected > * { box-shadow: inset 0 0 0 9999px %3$s55 !important; color: #10202c !important; }
  .table > thead > tr > th { background: %4$s; color: %1$s; }
  .shiny-notification { border-radius: 10px; border-left: 5px solid %2$s; }
  .progress-bar { background: %2$s; }
  .irs--shiny .irs-bar, .irs--shiny .irs-single, .irs--shiny .irs-from, .irs--shiny .irs-to { background: %2$s; border-color: %2$s; }
  a { color: %2$s; }
  ", d, m, l, pa)
}

## favicon, styles, logo bar
suite_page_parts <- function(app, repo, tagline = NULL) {
  ok <- suite_resources(repo)
  others <- setdiff(names(SUITE_APPS), app)
  gh <- shiny::HTML('<svg viewBox="0 0 16 16" width="18" height="18" aria-hidden="true" fill="currentColor"><path d="M8 0C3.58 0 0 3.58 0 8c0 3.54 2.29 6.53 5.47 7.59.4.07.55-.17.55-.38 0-.19-.01-.82-.01-1.49-2.01.37-2.53-.49-2.69-.94-.09-.23-.48-.94-.82-1.13-.28-.15-.68-.52-.01-.53.63-.01 1.08.58 1.23.82.72 1.21 1.87.87 2.33.66.07-.52.28-.87.51-1.07-1.78-.2-3.64-.89-3.64-3.95 0-.87.31-1.59.82-2.15-.08-.2-.36-1.02.08-2.12 0 0 .67-.21 2.2.82.64-.18 1.32-.27 2-.27.68 0 1.36.09 2 .27 1.53-1.04 2.2-.82 2.2-.82.44 1.1.16 1.92.08 2.12.51.56.82 1.27.82 2.15 0 3.07-1.87 3.75-3.65 3.95.29.25.54.73.54 1.48 0 1.07-.01 1.93-.01 2.2 0 .21.15.46.55.38A8.013 8.013 0 0016 8c0-4.42-3.58-8-8-8z"/></svg>')
  shiny::tagList(
    shiny::tags$head(
      if (ok) shiny::tags$link(rel = "icon", type = "image/png", href = paste0("suite-img/", app, "_icon.png")),
      shiny::tags$style(shiny::HTML(suite_css(app)))),
    shiny::tags$div(class = "wm-banner",
      if (ok) shiny::tags$img(class = "wm-logo", src = paste0("suite-img/", app, "_logo.png"), alt = SUITE_APPS[[app]]) else shiny::tags$h2(SUITE_APPS[[app]]),
      shiny::tags$div(class = "wm-right",
        shiny::tags$div(class = "wm-suite", "Part of the EwE tool suite with ",
                        lapply(seq_along(others), function(k) shiny::tagList(if (k > 1) if (k == length(others)) " and " else ", ", shiny::tags$b(SUITE_APPS[[others[k]]]))),
                        if (!is.null(tagline)) shiny::tagList(shiny::tags$br(), tagline)),
        shiny::tags$a(class = "wm-gh", href = SUITE_GITHUB, target = "_blank", rel = "noopener", title = "Code, README and issues on GitHub", gh, "Code and README"),
        if (ok) shiny::tags$a(href = SUITE_IMARES, target = "_blank", rel = "noopener",
                              shiny::tags$img(class = "wm-imares", src = "suite-img/imares_logo.png", alt = "iMARES - Integrated Marine Ecosystem Assessments")))))
}

## a card like the builder's: gradient header with step number and icon
suite_card <- function(title, ..., step = NULL, icon = NULL, class = "") {
  shiny::tags$div(class = paste("card wm-card", class),
    shiny::tags$div(class = "card-header wm-card-header",
      if (!is.null(step)) shiny::tags$span(class = "wm-step", step),
      if (!is.null(icon)) shiny::tags$span(class = "wm-icon", icon), title),
    shiny::tags$div(class = "card-body", ...))
}

## navigation bar: icon + name; tabs with a step number
suite_brand <- function(app) shiny::tags$span(shiny::tags$img(src = paste0("suite-img/", app, "_icon.png"), alt = ""), SUITE_APPS[[app]])
suite_tab <- function(step, label) if (is.null(step)) label else shiny::tags$span(shiny::tags$span(class = "wm-tabstep", step), label)
