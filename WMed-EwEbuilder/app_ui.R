## WMed-EwEbuilder - building Ecopath with Ecosim inputs for the Western Mediterranean
## (biomass, fisheries, P/B, Q/B, traits and diets). This file: app_ui.R
## =================================================================
## app_ui.R
## Created by: Daniel Vilas
##
## The page's controls (cards 0-7): built once when the page renders; the last
## expression is the UI that the page shows.
## Kept in its own R file (not inside WMed-EwEbuilder.qmd) so it can be
## edited and tested like any script, and RStudio's Visual editor cannot
## rewrap or overwrite it. Sourced by the page with local = TRUE.
## =================================================================

library(shiny)
## GFCM GSA polygons (official GFCM_GSA.zip, simplified to 5 % of the
## vertices for display; GSA 11 has two polygons, W and E Sardinia).
.gsa_geojson <- if (file.exists("gsa_boundaries_westmed.geojson"))
  paste(readLines("gsa_boundaries_westmed.geojson", warn = FALSE), collapse = "") else "null"
## Land for the survey hauls map (Natural Earth 1:10m land, public domain,
## clipped to 8W-18E, 33-46.5N and simplified), so the coast shows even
## without the online basemap.
.land_geojson <- if (file.exists("land_westmed.geojson"))
  paste(readLines("land_westmed.geojson", warn = FALSE), collapse = "") else "null"
## Country borders and names (Natural Earth 1:10m admin-0 countries, public
## domain; made by make_country_borders.R) for the management measures map
.countries_geojson <- if (file.exists("countries_westmed.geojson"))
  paste(readLines("countries_westmed.geojson", warn = FALSE), collapse = "") else "null"
## Spatial fisheries management measures (data/management_measures/, drawn by
## make_management_footprints.R): the map of the management measures explorer
.mgmt_file <- file.path("..", "data", "management_measures", "spatial_footprints.geojson")
.mgmt_geojson <- if (file.exists(.mgmt_file)) paste(readLines(.mgmt_file, warn = FALSE), collapse = "") else "null"
.gsa_names <- c("Northern Alboran", "Alboran Island", "Southern Alboran", "Algeria", "Balearic Islands",
                "Northern Spain", "Gulf of Lion", "Corsica", "Ligurian & N Tyrrhenian", "S & C Tyrrhenian", "Sardinia", "Northern Tunisia")
.card <- function(step, title, icon, ..., class = "") {
  tags$div(class = paste("card wm-card mb-3", class), id = paste0("wm-card-", step), `data-wmtitle` = title,
           tags$div(class = "card-header wm-card-header",
                    tags$span(class = "wm-step", step), tags$span(class = "wm-icon", icon), title),
           tags$div(class = "card-body", ...))
}
.switch <- function(id, label, help, value = TRUE) {
  tags$div(class = "form-check form-switch wm-switch",
           tags$input(class = "form-check-input", type = "checkbox", role = "switch", id = id,
                      checked = if (value) NA else NULL),
           tags$label(class = "form-check-label", `for` = id, label),
           tags$div(class = "wm-help", help))
}

tagList(
  ## Leaflet 1.9.4 (the GSA map) ships with the repo in WMed-EwEbuilder/leaflet/, so
  ## the map does not depend on reaching a CDN; the CDN copy is only a
  ## fallback if the local file is missing.
  ## (as an htmlDependency, so Shiny serves the folder itself: a plain
  ## src = "leaflet/leaflet.js" gave 404 under Run Document)
  if (file.exists("leaflet/leaflet.js"))
    htmltools::htmlDependency("leaflet-wm", "1.9.4", src = c(file = normalizePath("leaflet")),
                              script = "leaflet.js", stylesheet = "leaflet.css"),
  tags$script(HTML("if (typeof L === 'undefined') {
    document.write('<link rel=\"stylesheet\" href=\"https://cdnjs.cloudflare.com/ajax/libs/leaflet/1.9.4/leaflet.min.css\">');
    document.write('<script src=\"https://cdnjs.cloudflare.com/ajax/libs/leaflet/1.9.4/leaflet.min.js\"><\\/script>');
  }")),
  tags$style(HTML("
    .wm-card { border: 0; border-radius: 14px; box-shadow: 0 2px 12px rgba(16, 42, 67, .10); overflow: hidden; }
    .wm-card-header { background: linear-gradient(90deg, #0b4f6c 0%, #1b7f9e 100%); color: #fff; font-weight: 600;
                      font-size: 1.05rem; display: flex; align-items: center; gap: .55rem; border: 0; }
    .wm-step { background: rgba(255,255,255,.22); border-radius: 50%; width: 1.7rem; height: 1.7rem;
               display: inline-flex; align-items: center; justify-content: center; font-size: .9rem; }
    .wm-icon { font-size: 1.1rem; }
    .wm-help { font-size: .82rem; color: #6c757d; margin: .1rem 0 .6rem 0; }
    /* Ecospace maps explorer: one point in time, not a range - no filled bar, the date shown beside it */
    .wm-esp-slider .irs--shiny .irs-bar, .wm-esp-slider .irs-bar { background: transparent !important; border-color: transparent !important; }
    .wm-esp-slider .irs--shiny .irs-line { background: #dee2e6; }
    .wm-esp-slider .irs-min, .wm-esp-slider .irs-max { display: none !important; }   /* the tick labels show the range */
    .wm-esp-slider .irs-grid-text { color: #495057; font-size: .75rem; }
    .wm-esp-when { font-weight: 600; font-size: 1.05rem; color: #0b4f6c; margin: -.4rem 0 .5rem 0; }
    #wm-map { height: 460px; border-radius: 10px; border: 1px solid #dfe6ec; position: relative; overflow: hidden; }
    .wm-gl-gsa { color: #0b2a3d; font: 700 12px/1 system-ui, sans-serif; text-shadow: 0 0 3px #fff, 0 0 6px #fff; pointer-events: none; }
    .wm-gl-legend { position: absolute; right: 8px; top: 8px; z-index: 2; }
    .wm-gl-tip .maplibregl-popup-content { padding: 4px 8px; font-size: .8rem; }
    #wm-map .leaflet-tooltip { font-weight: 600; }
    table.dataTable tbody tr > td { box-shadow: none !important; }
    table.dataTable td.dt-nowrap, table.dataTable th.dt-nowrap { white-space: nowrap; }
    table.dataTable td.wm-wrap { white-space: normal; min-width: 260px; font-size: .78rem; line-height: 1.25; }
    #wm-ecopath-check-box .dataTables_filter { float: none; text-align: left; }
    .wm-ctry-lab { background: none; border: none; font: 600 12px/1 system-ui, sans-serif; color: #4a4237; white-space: nowrap; transform: translate(-50%, -50%);
                   text-shadow: 0 0 3px #fff, 0 0 3px #fff, 0 0 2px #fff; text-transform: uppercase; letter-spacing: .06em; }
    .wm-ctry-lab.wm-ctry-small { font-weight: 500; font-size: 10px; color: #7a7466; letter-spacing: .02em; }
    .wm-legend { background: rgba(255,255,255,.92); padding: .4rem .6rem; border-radius: 8px; font-size: .75rem;
                 line-height: 1.5; box-shadow: 0 1px 4px rgba(0,0,0,.2); }
    .wm-legend i { display: inline-block; width: 12px; height: 12px; border-radius: 3px; margin-right: 6px;
                   vertical-align: -1px; opacity: .8; }
    .wm-quick .btn { margin: 0 .3rem .35rem 0; border-radius: 20px; font-size: .8rem; padding: .2rem .7rem; }
    .wm-gsa-grid .shiny-options-group { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: .1rem .8rem; }
    .wm-gsa-grid .checkbox, .wm-gsa-grid .form-check { margin: 0; font-size: .88rem; }
    .wm-stat { background: #f3f8fb; border-radius: 12px; padding: .7rem .9rem; height: 100%; border-left: 4px solid #1b7f9e; }
    .wm-stat .v { font-size: 1.35rem; font-weight: 700; color: #0b4f6c; line-height: 1.2; }
    .wm-stat .l { font-size: .75rem; text-transform: uppercase; letter-spacing: .04em; color: #6c757d; }
    .wm-stat .n { font-size: .78rem; color: #6c757d; }
    .wm-stat.warn { border-left-color: #e0a100; }
    .wm-switch { margin-bottom: .2rem; }
    .wm-switch .form-check-input { width: 2.4em; height: 1.25em; cursor: pointer; }
    .wm-switch .form-check-label { font-weight: 600; margin-left: .35rem; cursor: pointer; }
    #run { font-size: 1.1rem; padding: .65rem 1.6rem; border-radius: 30px; box-shadow: 0 3px 10px rgba(13,110,253,.3); }
    .wm-fg-table { max-height: min(65vh, 600px); overflow: auto; border: 1px solid #e3e9ee; border-radius: 8px; }
    .wm-fg-table table { font-size: .8rem; margin: 0; border-collapse: separate; border-spacing: 0; }
    .wm-fg-table thead th { position: -webkit-sticky; position: sticky; top: 0; z-index: 2; background: #f3f8fb; box-shadow: inset 0 -1px 0 #cfdbe3; }
    .wm-fg-table .shiny-html-output table, .wm-fg-table .table { margin: 0; }
    .wm-config { background: #1e1e2e; color: #cdd6f4; padding: .9rem 1.1rem; border-radius: 10px;
                 font-size: .8rem; white-space: pre; overflow-x: auto; margin: 0; border: 0; }
    .wm-results .nav-link { font-weight: 600; }
    .wm-downloads .btn { margin: 0 .3rem .3rem 0; border-radius: 20px; }
    .wm-results img { border-radius: 8px; cursor: zoom-in; }
    .wm-view { margin-bottom: .8rem; gap: .4rem; }
    .wm-view .nav-link { border-radius: 20px; padding: .35rem 1rem; }
    .wm-key-img { width: 100%; margin-top: .6rem; }
    .wm-filter { display: flex; flex-wrap: wrap; gap: .35rem; align-items: center; margin-bottom: .8rem; }
    .wm-filter .btn { border-radius: 20px; font-size: .8rem; padding: .2rem .75rem; }
    .wm-filter input { max-width: 240px; margin-left: auto; border-radius: 20px; font-size: .85rem; }
    .wm-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(230px, 1fr)); gap: .8rem; }
    .wm-thumb { background: #fff; border: 1px solid #e3e9ee; border-radius: 10px; padding: .45rem; transition: box-shadow .15s; }
    .wm-thumb:hover { box-shadow: 0 4px 14px rgba(16, 42, 67, .15); }
    .wm-thumb img { width: 100%; height: 170px; object-fit: contain; background: #fff; }
    .wm-thumb-name { font-size: .76rem; color: #34495e; margin-top: .3rem; word-break: break-word; line-height: 1.25; }
    .wm-thumb-folder { font-size: .68rem; color: #1b7f9e; text-transform: uppercase; letter-spacing: .03em; }
    #wm-lightbox { position: fixed; inset: 0; background: rgba(10, 20, 30, .92); z-index: 2000; display: none; overflow: hidden; }
    #wm-lightbox img { position: absolute; top: 0; left: 0; transform-origin: 0 0; cursor: grab; max-width: none; user-select: none; }
    #wm-lightbox .wm-lb-bar { position: absolute; top: 12px; right: 16px; z-index: 2001; display: flex; gap: .4rem; }
    #wm-lightbox .wm-lb-bar button { border: 0; border-radius: 20px; padding: .35rem .85rem; font-weight: 600; background: #fff; color: #0b4f6c; }
    #wm-lightbox .wm-lb-name { position: absolute; top: 16px; left: 18px; color: #eceff1; font-size: .9rem; z-index: 2001; max-width: 55%; }
    #wm-lightbox .wm-lb-hint { position: absolute; bottom: 12px; left: 50%; transform: translateX(-50%); color: #cfd8dc; font-size: .8rem; z-index: 2001; }
  ")),

  ## Page navigation: jump to Run / Results / Methods, and hide the methods
  ## text while working with the run controls (the choice is remembered in
  ## this browser).
  tags$style(HTML("
    #wm-nav { position: fixed; top: 10px; right: 14px; z-index: 1500; display: flex; gap: .3rem; background: rgba(255,255,255,.95);
              border-radius: 22px; padding: .25rem .35rem; box-shadow: 0 2px 10px rgba(16,42,67,.18); }
    #wm-nav a, #wm-nav button { border: 0; border-radius: 18px; padding: .2rem .7rem; font-size: .85rem; font-weight: 600;
              color: #0b4f6c; background: transparent; text-decoration: none; }
    #wm-nav a:hover, #wm-nav button:hover { background: #e6f2f6; }
    body.wm-hide-methods .wm-methods-section { display: none !important; }
    #TOC ul.wm-toc-app, #TOC ul.wm-toc-app ul { display: block !important; padding-left: .8rem; }
    #TOC ul.wm-toc-app a.nav-link { font-size: .85em; padding-top: .1rem; padding-bottom: .1rem; }
    @media (max-width: 600px) { #wm-nav { top: auto; bottom: 10px; right: 10px; } }
  ")),
  tags$div(id = "wm-nav",
    tags$a(href = "#sec-configure", "Settings"),
    tags$a(href = "#wm-results-card", "Results"),
    tags$a(href = "#overview", id = "wm-nav-methods", "Methods"),
    tags$button(type = "button", id = "wm-toggle-methods", title = "Show or hide the methods text", "Hide methods")),
  ## Table of contents (right-hand band): the cards of section 1 (and the
  ## parts of Results) as sub-entries of "Configure and run the pipeline",
  ## so plots, results and the FG explorer can be reached in one click.
  tags$script(HTML("
    $(function () {
      var top = $('#TOC a[href=\"#sec-configure\"]').first();
      if (!top.length || top.siblings('ul.wm-toc-app').length) return;
      var ul = $('<ul class=\"wm-toc-app\"></ul>');
      function add(list, href, txt, tab, openIt) {
        var a = $('<a class=\"nav-link\"></a>').attr('href', href).text(txt);
        if (tab) a.on('click', function () { var b = $('[data-bs-target=\"' + tab + '\"]'); if (b.length) b.trigger('click'); });
        if (openIt) a.on('click', function () { var d = document.querySelector(href); if (d && d.tagName === 'DETAILS') d.open = true; });
        var li = $('<li></li>').append(a); list.append(li); return li;
      }
      $('.wm-card[id^=\"wm-card-\"]').each(function () {
        var li = add(ul, '#' + this.id, $(this).data('wmtitle'));
        if (this.id === 'wm-card-7') {
          var sub = $('<ul></ul>');
          add(sub, '#run_summary', 'Run summary');
          var ex = add(sub, '#wm-results-explorers', 'Results explorers'), exl = $('<ul></ul>');
          // every explorer card of the page, in page order, named by its own title (a new card is listed by itself)
          $('details.card[id^=\"wm-\"]').each(function () {
            var t = $(this).children('summary').first().text().trim(); if (t) add(exl, '#' + this.id, t, null, true); });
          ex.append(exl);
          add(sub, '#results', 'Key plots', '#wm-view-key');
          add(sub, '#results', 'All plots', '#wm-view-all');
          li.append(sub);
        }
      });
      top.after(ul);
    });
  ")),
  tags$script(HTML("
    $(function () {
      var conf = document.getElementById('sec-configure');
      var sec = conf ? conf.closest('section') : null;
      if (sec) $(sec).nextAll('section').addClass('wm-methods-section');
      var key = 'wm-hide-methods';
      function apply(h) { $('body').toggleClass('wm-hide-methods', h); $('#wm-toggle-methods').text(h ? 'Show methods' : 'Hide methods'); }
      var h = false; try { h = localStorage.getItem(key) === '1'; } catch (e) {}
      apply(h);
      $('#wm-toggle-methods').on('click', function () { h = !h; apply(h); try { localStorage.setItem(key, h ? '1' : '0'); } catch (e) {} });
      $('#wm-nav-methods').on('click', function () { if (h) { h = false; apply(h); try { localStorage.setItem(key, '0'); } catch (e) {} } });
    });
  ")),

  ## Other apps of the EwE tool suite ----------------------------------------
  tags$div(class = "wm-suite", style = "display:flex;flex-wrap:wrap;align-items:center;gap:.5rem;margin:.2rem 0 1rem;padding:.6rem .9rem;border:1px solid #d0d7de;border-radius:.6rem;background:#f7f9fa",
    tags$strong("Other tools of the suite:"),
    actionButton("suite_diet", tagList(tags$img(src = "images/dietminer_icon.png", alt = "", style = "height:22px;margin-right:.35rem;vertical-align:-5px"), "DietMiner"),
                 class = "btn-sm btn-outline-success",
                 title = "Diets of marine organisms from the literature: find papers, read their diet data, validate it and export it to the trophic database"),
    actionButton("suite_runner", tagList(tags$img(src = "images/ewerunner_icon.png", alt = "", style = "height:22px;margin-right:.35rem;vertical-align:-5px"), "EwERunner"),
                 class = "btn-sm btn-outline-primary",
                 title = "Ecosim and Ecospace runs under different parameter configurations: batches, maps and comparisons"),
    actionButton("suite_diag", tagList(tags$img(src = "images/diagnosewe_icon.png", alt = "", style = "height:22px;margin-right:.35rem;vertical-align:-5px"), "DiagnosEwE"),
                 class = "btn-sm", style = "background:#fff;border:1px solid #b45f13;color:#7a3e0c",
                 title = "Diagnostics of an EwE model: flags per group, PREBAL checks across trophic levels, EE and what drives it, a report"),
    uiOutput("suite_links", inline = TRUE),
    tags$small(class = "text-muted", "each opens in a new tab, started from this R session (first start: a few seconds)"),
    tags$script(HTML("(function () { function reg() { Shiny.addCustomMessageHandler('wm_open_url', function (u) { window.open(u, '_blank'); }); }
      if (window.Shiny && Shiny.addCustomMessageHandler) reg(); else $(document).on('shiny:connected', reg); })();"))),

  ## 0. Folders on this computer -------------------------------------------
  .card("0", "Folders on this computer", "\U0001F4C1", uiOutput("folders"),
    tags$div(class = "mt-2",
      actionButton("setup_check", "Check setup", icon = icon("stethoscope"), class = "btn-sm btn-outline-secondary"),
      actionButton("cm_install", "Install the Copernicus tool", icon = icon("download"), class = "btn-sm btn-outline-secondary ms-1",
                   title = "Only for 05 environment: installs copernicusmarine in its own Python environment (~/.copernicusmarine-venv)"),
      tags$small(class = "text-muted ms-2", "folders, pCloud, R packages, internet and the Copernicus login - run it on a new computer first"),
      uiOutput("setup_report"))),

  ## 1. Area -------------------------------------------------------------
  .card("1", "Model area", "\U0001F5FA",
    fluidRow(
      column(7, tags$div(id = "wm-map"),
             tags$div(class = "wm-help", "Click a GSA to add or remove it. GSAs 3, 4 and 12 (orange) have no MEDITS survey and take the survey density per km\u00b2 of the others.")),
      column(5,
        radioButtons("area_mode", NULL, inline = TRUE,
                     choices = c("Western Med GSAs" = "westmed", "Custom region" = "custom"), selected = "westmed"),
        conditionalPanel("input.area_mode == 'westmed'",
          tags$div(class = "wm-quick",
            tags$button(type = "button", class = "btn btn-sm btn-outline-primary", `data-gsas` = "1,2,3,4,5,6,7,8,9,10,11,12", "All 1-12"),
            tags$button(type = "button", class = "btn btn-sm btn-outline-primary", `data-gsas` = "1,2,5,6,7,8,9,10,11", "MEDITS GSAs"),
            tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", `data-gsas` = "1,2,5,6", "Spain"),
            tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", `data-gsas` = "7,8", "France"),
            tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", `data-gsas` = "9,10,11", "Italy"),
            tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", `data-gsas` = "1,2,3,4,5,6,7,8,9,10,11", "Without Tunisia"),
            tags$button(type = "button", class = "btn btn-sm btn-outline-danger", `data-gsas` = "", "Clear")),
          tags$div(class = "wm-gsa-grid",
            checkboxGroupInput("gsas", NULL, choices = setNames(1:12, paste0(1:12, " - ", .gsa_names)), selected = 1:12)),
          radioButtons("basis", "Area basis (A_model)",
                       choices = c("Whole GSA, coast to bottom" = "whole_gsa", "MEDITS strata 10-800 m only" = "medits_10_800"),
                       selected = "whole_gsa"),
          tags$div(class = "wm-help", "Every t/km\u00b2 is per km\u00b2 of this area. Whole GSA: depths outside 10-800 m filled with AquaMaps."),
          tags$div(class = "wm-help", tags$strong("Note: "), "groups the surveys cannot measure (plankton, seagrass, megafauna...) were estimated for the whole model area (GSAs 1-12). With a filtered area their biomass can change and may not represent the smaller area well.")),
        conditionalPanel("input.area_mode == 'custom'",
          textInput("area_name", "Area name (AREA_NAME)", "custom_region"),
          tags$div(class = "wm-help", "Used for the output subfolder, so runs for different regions do not overwrite each other."),
          radioButtons("custom_type", "Region defined by", inline = TRUE,
                       choices = c("Shapefile / polygon file" = "shapefile", "Lon/lat box" = "bbox"), selected = "shapefile"),
          conditionalPanel("input.custom_type == 'shapefile'",
            fileInput("custom_shp", "Upload the region (CUSTOM_SHAPEFILE_PATH)", multiple = TRUE, width = "100%",
                      accept = c(".zip", ".shp", ".shx", ".dbf", ".prj", ".cpg", ".geojson", ".json", ".gpkg", ".kml"),
                      placeholder = "a .zip of the shapefile, or .shp+.shx+.dbf+.prj, or .geojson/.gpkg"),
            tags$div(class = "wm-help", "Any CRS (reprojected to WGS84). Each polygon becomes one area of the model."),
            actionButton("custom_example", "Use the example: Mediterranean cetacean migration corridor", icon = icon("map"), class = "btn-outline-primary btn-sm mt-1"),
            tags$div(class = "wm-help", "Spanish Marine Protected Area between the Catalan-Valencian coast and the Balearic Islands (46,386 km\u00b2; boundary from Real Decreto 699/2018). Files in WMed-EwEbuilder/example_regions/.")),
          conditionalPanel("input.custom_type == 'bbox'",
            fluidRow(column(6, numericInput("bbox_xmin", "Lon min", 2, step = 0.1)), column(6, numericInput("bbox_xmax", "Lon max", 8, step = 0.1))),
            fluidRow(column(6, numericInput("bbox_ymin", "Lat min", 38, step = 0.1)), column(6, numericInput("bbox_ymax", "Lat max", 42, step = 0.1)))),
          tags$div(class = "alert alert-info py-2 small",
                   "A custom region runs the ticked scripts (normally 01-04 and 06) for that region; outputs go to their own subfolder, out_dir/<area name>. Biomass comes from the hauls inside the region (FGs the survey cannot measure take the Western Med density per km\u00b2, so run the Western Med first); catch comes from the GSA(s) the region overlaps, per km\u00b2; P/B, Q/B, F and diets then follow the region's own biomass and species shares.")))),
    tags$hr(),
    uiOutput("area_summary")),

  ## Functional groups ----------------------------------------------------
  .card("2", "Food web structure: species and FG table", "\U0001F41F",
    fluidRow(
      column(6, selectInput("fg_file", "FG file in the pCloud data folder (FG_SPECIES_FILE)", choices = NULL, width = "100%")),
      column(6, fileInput("fg_upload", "or upload a csv", accept = ".csv", width = "100%",
                          placeholder = "columns FG_number, FG_name, species"))),
    tags$div(class = "mb-2",
      downloadButton("dl_fg_template", "Download the FG table shown (template)", class = "btn-sm btn-outline-secondary"),
      tags$span(class = "wm-help ms-2", "Edit it (add species, merge or split FGs) and upload it back above.")),
    uiOutput("fg_summary"),
    div(class = "d-flex flex-wrap align-items-end gap-3 mt-3",
        radioButtons("fw_view", "Show", inline = TRUE, choices = c("By FG" = "fg", "By species" = "sp"), selected = "fg"),
        selectInput("fw_fg", "Functional group", choices = c("All FGs" = ""), width = "300px"),
        textInput("fw_search", "Search (species or FG name)", width = "240px", placeholder = "e.g. Merluccius, hake"),
        tags$div(class = "mb-3", downloadButton("dl_fw_sp", "Download the FG table with biomass and q (csv)", class = "btn-sm btn-outline-secondary"))),
    uiOutput("fg_table_view"),
    tags$div(class = "wm-help", "Biomass of the last run (Ecopath years). By FG: B with q = the FG's Ecopath B; B without q = the sum of its species without catchability. By species: q, B with and without q and the species' share of its FG (B proportion). B without q: for an FG whose B is a MEDITS value, the FG B scaled by the raw / q-corrected survey biomass and split by the raw shares; for other FGs (acoustic series, stock assessment, literature) q only changes the split, not the FG total. MEDIAS acoustic has no q. The download is the FG table with these columns added (B_with_q_t_km2, B_without_q_t_km2, prop_with_q, prop_without_q)."),
    tags$hr(),
    tags$h6("Diet matrix (04)"),
    checkboxGroupInput("diet_sources", "Diet data sources, in order of priority", inline = TRUE,
                       c("dietcalcR (diet calculator, internal diet database)" = "dietcalc",
                         "MAISHA" = "maisha", "FishBase / SeaLifeBase" = "fishbase", "EcoBase models" = "ecobase"),
                       selected = c("dietcalc", "maisha", "fishbase", "ecobase")),
    conditionalPanel("input.diet_sources.indexOf('dietcalc') > -1",
      fluidRow(column(4, textInput("dietcalc_dir", "dietcalcR folder", value = "", width = "100%", placeholder = "pCloud data/diet/dietcalcR")),
               column(4, textInput("dietcalc_db", "Diet database (.accdb, .sqlite or folder of csv)", value = "", width = "100%", placeholder = "pCloud data/diet/dietcalc_db")),
               column(4, textInput("dietcalc_config", "Compatibility tables folder", value = "", width = "100%", placeholder = "pCloud data/diet/dietcalc_config"))),
      fluidRow(column(4, selectInput("dietcalc_region", "Region of the model in the database", width = "100%",
                                     c("From the model area (card 1)" = "auto", "Western Mediterranean Sea", "North-western Mediterranean", "Mediterranean Sea",
                                       "Catalan Sea", "Balearic Sea", "Lion Gulf", "Ligurian Sea", "Tyrrhenian Sea"))),
               column(4, selectInput("dietcalc_nobio", "Prey with no FG of the model", width = "100%",
                                     c("Drop (renormalise the column)" = "drop", "Imports" = "imports"))))),
    tags$div(class = "mb-2", downloadButton("dl_diet_src", "Download the diet matrix of each source (.zip)", class = "btn-sm btn-outline-secondary")),
    tags$div(class = "wm-help", "Each ticked source builds its own predator FG \u00d7 prey FG matrix (diet/dietcalc, diet/MAISHA, diet/FishBase), all in the download and in the Diet explorer (Results). The model\u2019s matrix takes each predator FG from the first ticked source that has it: dietcalcR, then MAISHA and FishBase/SeaLifeBase (MAISHA first per species), then EcoBase and the literature table; diet_provenance_by_predator_fg.csv says which. If dietcalcR or its database is not found, the run says so in the 04 log and uses the other sources. dietcalcR (iMARES diet calculator) runs its scenario with the inputs of this page: the FGs and species of the FG table, the region of the model area (from the GSAs of card 1, unless another region is picked here) and the Ecopath years. It scores every record of the diet database by region, years, type of data and method, selects and merges the studies of each predator species and weights the species of an FG by their biomass in the model (01). Its diets replace the pipeline\u2019s for the predator FGs it covers; the pipeline fills the rest. Empty boxes = the default pCloud folders. An Access database needs the Access driver (Windows) or mdbtools on a Mac; otherwise export its tables (Diets_data, Species_data, Region, Collecting_data_codes, Diet_method) to SQLite or comma-separated csv files in one folder. Outputs: diet/dietcalc/ and diet_provenance_by_predator_fg.csv.")),

  ## 3. Years ----------------------------------------------------------------
  .card("3", "Years", "\U0001F4C5",
    fluidRow(
      column(6, sliderInput("ecopath_years", "Ecopath baseline (YEAR_ECOPATH)", min = 1990, max = 2023, value = c(1994, 1996), step = 1, sep = "", width = "100%")),
      column(6, sliderInput("ts_years", "Ecosim time series (TS_YEARS)", min = 1990, max = 2023, value = c(1995, 2023), step = 1, sep = "", width = "100%"))),
    tags$div(class = "wm-help", "Used by every script: biomass (01), catch, landings, discards and effort (02, from the first Ecopath or Ecosim year to the last Ecosim year), P/B and Q/B (03), diets (04) and the environmental drivers (05, 05b).")),

  ## 4. Biomass settings (01, 01b) ---------------------------------------------
  .card("4", "Biomass settings (01 biomass, 01b unsurveyed groups)", "\U0001F4E5",
    tags$div(class = "wm-help mb-2", "Biomass comes from the MEDITS trawl and MEDIAS acoustic surveys (2024 MEDBS data) and, for groups they cannot measure, from literature and models (01b)."),
    fluidRow(
      column(6,
        tags$h6("Survey density (MEDITS, MEDIAS)"),
        .switch("strata", "Strata-weighted density (STRATA)", "Off = simple mean density instead of the depth-stratum (area-weighted) estimator.", TRUE),
        .switch("drop_outliers", "Remove flagged outlier hauls (DROP_OUTLIERS)", "Off = outliers are only reported in survey_outliers_flagged.csv.", TRUE),
        .switch("extra_data", "Add the extra survey and assessment files (USE_EXTRA_DATA)",
                "Files in data/extra_data on pCloud fill what the standard data lack: MEDITS hauls for GSA-years missing from the JRC files (Spain GSA 1, 2 and 6 in 2022, GSA 6 in 2023), MEDIAS acoustic biomass (GSA 6 2022, GSA 7 2002) and newer GFCM STAR assessments (anchovy and sardine GSA 7). What was added: extra_medits_hauls_added.csv and star_extra_REVIEW.csv.", TRUE),
        .switch("catch_q", "Catchability correction (APPLY_CATCHABILITY)",
                "Divides MEDITS density by the species catchability q. Default table: catchability_factors_ecotrans_medits_2021_spp.csv (pCloud), from Lloret-Lloret (2023, PhD thesis, Universitat de Barcelona): Fraser et al. (2007) for fish, Fiorentino et al. (2013) for sardine and anchovy, stock assessments (STECF 2021) for hake, red mullet, deep-water rose shrimp and Norway lobster, 0.2 for cephalopods. Upload your own below (columns ScientificName, q).", TRUE),
        conditionalPanel("input.catch_q",
          fileInput("catch_upload", "Own catchability table (CATCHABILITY_FILE, optional)", accept = ".csv", width = "100%",
                    placeholder = "csv with ScientificName and q"),
          tags$div(class = "mb-2", downloadButton("dl_catch_template", "Download the default catchability table (template)",
                                                  class = "btn-sm btn-outline-secondary")))),
      column(6,
        tags$h6("Ecopath baseline and Ecosim series"),
        .switch("fill_b", "Fill missing Ecopath_B with a later-years mean (ECOPATH_B_FILL_MODE)",
                "FGs with no biomass in the Ecopath years get their mean over the years below (else the nearest year with data). Expanding FGs always get 0.00001 t/km\u00b2. Off = nearest single year only.", TRUE),
        conditionalPanel("input.fill_b",
          sliderInput("fill_years", "Years for the mean (ECOPATH_B_FILL_YEARS)", min = 1990, max = 2023, value = c(1995, 2000),
                      step = 1, sep = "", width = "100%")),
        .switch("normalize_ts", "Ecosim series as relative index (NORMALIZE_TS)", "Off = raw density (t/km\u00b2) instead of first value = 1.", TRUE),
        .switch("ecosim_drop_outliers", "Remove outlier years from the Ecosim series (ECOSIM_DROP_OUTLIERS)", "Same rule as the Ecopath hauls, applied to the years of each series (Q3 + 3 IQR on log1p, high values only, 2+ high years kept). Off = outlier years are only reported in ecosim_ts_outliers_REVIEW.csv.", TRUE),
        selectInput("sp_src", "Sardine and anchovy biomass (SMALL_PELAGIC_SOURCE)", width = "100%",
                    choices = c("MEDIAS acoustic survey, per-GSA series" = "medias",
                                "MEDITS bottom-trawl survey" = "medits",
                                "Stock assessments (GFCM STAR / RAM Legacy), per GSA" = "stock_assessment"), selected = "medias"),
        tags$div(class = "wm-help mb-2", "Applies to the FGs MEDIAS measures. MEDITS undersamples pelagic fish. Stock assessments: GSAs without an assessment get the median of the assessed GSAs."),
        tags$h6(class = "mt-3", "Groups the surveys can't measure (01b)"),
        selectInput("phyto_src", "Phytoplankton B and P/B (PHYTO_SOURCE)", width = "100%",
                    choices = c("Copernicus MedBFM, from 05 environment (same source as the Ecosim NPP forcing and the Ecospace maps)" = "copernicus",
                                "ISIMIP COBALT2 1995 (B), EcoBase (P/B)" = "isimip"), selected = "copernicus"),
        tags$div(class = "wm-help mb-2", "Copernicus: B = MedBFM phytoplankton carbon and P/B = MedBFM NPP / phytoplankton carbon, both over the Ecopath years (PISCES scaled to MedBFM before 1999); Large/Small split from satellite size classes. 05 runs before 01 when its outputs are missing (Copernicus login needed). The biomass is set in 01b; the P/B goes to the workbook in 03."))),
    tags$hr(),
    tags$h6("Upload biomass from any survey"),
    tags$div(class = "wm-help", "Any survey, any species or FG: a csv with ",
             tags$code("species"), " (scientific name; blank for a whole FG), ", tags$code("fg_name"), " (the FG of the row: for a whole FG, a species not in the FG table, or a species in several FGs), ",
             tags$code("year"), ", ", tags$code("biomass_t_km2"), " (t wet weight per km\u00b2 of the model area) and ", tags$code("overwrite"),
             " (TRUE/FALSE per row, default TRUE); optionally ", tags$code("area_km2"), " (when the biomass holds for a smaller area) and ", tags$code("reference"), ". ",
             tags$strong("overwrite = TRUE:"), " the value replaces the species' (or FG's) biomass of that year, whatever its source (MEDITS/MEDIAS, stock assessment, acoustic series, literature; a species' part of its FG = the FG value \u00d7 its share of the FG survey biomass). ",
             tags$strong("overwrite = FALSE:"), " the value is used only where there is no other biomass that year (fills gaps). Years not in the file keep the other sources. Changes: manual_density_override_applied.csv."),
    fileInput("other_survey_upload", NULL, accept = ".csv", width = "100%", buttonLabel = "Upload survey biomass (csv)",
              placeholder = "species, fg_name, year, biomass_t_km2, overwrite [, area_km2, reference]"),
    uiOutput("other_survey_info"),
    downloadButton("dl_other_survey_template", "Download an empty template", class = "btn-sm btn-outline-secondary"),
    tags$div(class = "wm-help mt-2", "Runs with an uploaded survey go to their own output folder (\u2026__survey-own), so the default results are kept.")),

  ## 5. Environment (05) and Ecospace maps (05b) ---------------------------------
  .card("5", "Environment and Ecospace settings (05 environment, 05b Ecospace maps)", "\U0001F30A",
    tags$div(class = "wm-help mb-2",
      "05 environment gets monthly temperature, salinity, NPP and phytoplankton from Copernicus Marine (Ecosim forcing and, with PHYTO_SOURCE = Copernicus in card 4, the Ecopath phytoplankton). ",
      "Its first run downloads several GB; later runs only fetch new years. It needs a Copernicus Marine account: ",
      actionLink("cm_login_link", "enter or change the login"), "."),
    tags$script(HTML("document.addEventListener('toggle', function (e) { if (e.target.open && window.jQuery) { jQuery(e.target).trigger('shown'); jQuery(window).trigger('resize'); } }, true);")),
    tags$details(class = "wm-esp mb-3",
      tags$summary(tags$strong("\u25B8 Climate scenarios of the drivers (05s): settings"), tags$span(class = "wm-help ms-2",
        "click to open - temperature, salinity and NPP continued to the future under SSP scenarios, for Ecosim and Ecospace")),
      tags$div(class = "mt-2",
        fluidRow(column(8, checkboxGroupInput("env_scen", "Scenarios", inline = TRUE,
                                              choices = c("SSP1-2.6" = "ssp126", "SSP2-4.5" = "ssp245", "SSP3-7.0" = "ssp370", "SSP5-8.5" = "ssp585"),
                                              selected = character(0))),
                 column(4, numericInput("env_scen_end", "Until (year)", value = 2050, min = 2030, max = 2100, step = 5, width = "100%"))),
        tags$div(class = "wm-help mb-1", tags$strong("Optional: "), "tick one or more scenarios to make them (none ticked = only the historical drivers). They add about 20 minutes or more to 05 and 05b; the climate model files are downloaded once and reused."),
        tags$div(class = "wm-help", tags$strong("What they are: "), "the same drivers as 05 (surface and bottom temperature, surface salinity, NPP) continued from the last historical year to the year above, under climate scenarios of CMIP6. Each scenario is one plausible path of emissions, not a forecast: SSP1-2.6 (strong mitigation, about +1.8 \u00b0C of global warming by 2100), SSP2-4.5 (middle of the road, about +2.7 \u00b0C), SSP3-7.0 (high emissions, about +3.6 \u00b0C), SSP5-8.5 (very high emissions, about +4.4 \u00b0C; IPCC AR6). Until 2050 they differ less than later in the century."),
        tags$div(class = "wm-help mt-1", tags$strong("How: "), "the climate models GFDL-ESM4 and IPSL-CM6A-LR (ISIMIP3b, 1\u00b0, monthly) give the change of each month relative to the last 20 historical years (e.g. 2004-2023); the mean of the two models\u2019 change, smoothed with an 11-year running mean, is added to the Copernicus map of that month over those years (NPP: multiplied), so the future keeps the historical level, pattern and seasonal cycle and takes the trend of the climate models (delta method). Bias adjustment per map cell and month: model mean bias removed, year-to-year spread scaled to the hindcast (when not smoothed), and the scenario continues from the last historical year: the observed trend level is kept and the last year's anomaly (e.g. a heatwave) fades out over 10 years, so the series join without a step (environment_scenarios_continuity.csv). Limits: the pattern of the change is that of 1\u00b0 models, extremes are not shifted more than the mean, only two models, NPP is less certain than temperature."),
        tags$div(class = "wm-help mt-1", tags$strong("Outputs and use: "), "environment/scenarios/<scenario>/: monthly maps and Ecosim forcing series (historical months followed by the scenario\u2019s, relative to the Ecopath year, ready as Ecosim forcing functions); 05b makes their Ecospace maps: <base map>/historical/ and <base map>/<scenario>/, each with the folders sst, sbt, sss, pp (and phyc) - point Ecospace to a scenario folder instead of historical/. Runs with 05 (and 05b for the maps); the first run downloads the model files (only the model area when the ISIMIP service can cut it out), later runs reuse them. ISIMIP3b has SSP1-2.6, SSP3-7.0 and SSP5-8.5; SSP2-4.5 is made only if its files exist (the log says so). More in the documentation below (Climate scenarios of the drivers)."))),
    tags$details(class = "wm-esp",
      tags$summary(tags$strong("\u25B8 Ecospace maps (05b): settings"), tags$span(class = "wm-help ms-2",
        "click to open - monthly ASCII maps of temperature, salinity, NPP and phytoplankton on your Ecospace grid")),
      tags$div(class = "mt-2",
        tags$div(class = "wm-help mt-1", "05b regrids the monthly maps of 05 (temperature, salinity, bottom temperature, NPP, phytoplankton carbon) onto the Ecospace base map: same rows, columns, corner and cell size, coastal gaps filled from the neighbouring cells, land = NODATA. No download: rerun 05b alone for another resolution."),
        radioButtons("esp_grid_mode", "Base map", inline = TRUE, width = "100%",
                     choices = c("Common grid" = "common", "Make it at a resolution" = "cell", "Use my depth .asc" = "file"), selected = "common"),
        conditionalPanel("input.esp_grid_mode == 'common'",
          fluidRow(column(6, selectInput("esp_common_grid", "Region and resolution", choices = NULL, width = "100%")),
                   column(6, tags$div(class = "wm-help mt-4", textOutput("esp_common_info", inline = TRUE)))),
          tags$div(class = "wm-help", "Shared grids of the repo (grids/, made by 05g_common_grids.R): West Med (GSA 1-12), NW Med (GSA 6-7), Alboran, Balearic, Tyrrhenian, Sardinia-Corsica and the downscaling workshop's 0.1\u00b0 grid, each at 30, 15, 10, 6, 5 and 2.5 arc-min. All sit on one lattice (corners on whole multiples of the cell size), so projects that use the same grid get drivers and Ecospace outputs on the same cells, and the resolutions nest (one 10' cell = 2 x 2 cells of 5'). Load the grid's depth map (depth_used.asc next to the drivers) as the Ecospace depth map.")),
        conditionalPanel("input.esp_grid_mode == 'cell'",
          fluidRow(column(6, numericInput("esp_cell_arcmin", "Cell size (arc-minutes)", value = 10, min = 0.5, max = 60, step = 0.5, width = "100%")),
                   column(6, tags$div(class = "wm-help mt-4", textOutput("esp_cell_km", inline = TRUE)))),
          tags$div(class = "wm-help", "Depth from the EMODnet bathymetry (1 arc-min, data/Bathymetry): a cell is water when at least half of it is below sea level, with the mean depth of that part; cells outside the model area are land. The depth map is written next to the drivers (depth_used.asc): load it as the Ecospace depth map.")),
        conditionalPanel("input.esp_grid_mode == 'file'",
          fileInput("ecospace_depth_upload", NULL, multiple = TRUE, accept = c(".asc", ".prj"), width = "100%",
                    buttonLabel = "Upload depth .asc", placeholder = "depth map (+ .prj if projected)"),
          uiOutput("ecospace_depth_info")),
        uiOutput("esp_out_where"),
        fluidRow(column(6, selectInput("esp_step", "Time step", c("Monthly" = "monthly", "Annual mean" = "annual"), width = "100%")),
                 column(6, selectInput("esp_scaling", "Values", c("Absolute (deg C, PSU, g C m-2 ...)" = "absolute",
                                                                  "Relative to the base year (= 1)" = "relative"), width = "100%"))),
    tags$div(class = "wm-help", "Tick \u201c05b Ecospace maps\u201d in Scripts to run (card 6, Run), or use the link \u201conly 05b\u201d there. 05 must have run once."))),
    tags$details(class = "wm-esp mt-3",
      tags$summary(tags$strong("\u25B8 Ecospace response functions (05c): settings"), tags$span(class = "wm-help ms-2",
        "click to open - response of each FG to depth, SST, SBT, salinity and NPP, from AquaMaps")),
      tags$div(class = "mt-2",
    tags$div(class = "wm-help", "One function per FG and driver (depth, bottom and surface temperature, salinity, NPP), 1200 values between X min and X max, maximum 1, as EwE keeps them (environment/ecospace_responses/): the AquaMaps envelopes (trapezoids) of the FG\u2019s species weighted by their share of the FG biomass. 05c runs with 05b and also writes the values each driver takes in the Ecospace maps (ecospace_driver_distribution.csv), drawn behind the curves in the Responses explorer.")))),

  ## 6. Run ----------------------------------------------------------------
  .card("6", "Run", "\u25B6\ufe0f",
    tags$div(class = "mb-2 pb-2 border-bottom",
      checkboxGroupInput("steps_chk", "Scripts to run (RUN_STEPS)", inline = TRUE,
                         choices = c("01 biomass" = 1, "02 fisheries" = 2, "03 P/B, Q/B" = 3, "04 diets" = 4, "05 environment" = 5,
                                     "05b Ecospace maps + 05c responses" = 6, "06 diagnostics" = 7),
                         selected = c(1:4, 7)),
      tags$div(class = "mb-2",
        actionLink("steps_all", "all 01-06"), " \u00b7 ", actionLink("steps_main", "01-04 + 06"), " \u00b7 ", actionLink("steps_none", "none"), " \u00b7 ",
        actionLink("steps_after1", "02-04 + 06 (keep biomass)"), " \u00b7 ", actionLink("steps_only_diag", "only 06"), " \u00b7 ", actionLink("steps_only_env", "only 05 + 05b"), " \u00b7 ", actionLink("steps_only_esp", "only 05b (new base map)")),
      tags$small(class = "text-muted d-block mb-1",
        "The scripts run in this order; 06 diagnostics runs last, so it checks the outputs of all the others. ",
        "The settings of each script are in the cards above (4 biomass, 5 environment and Ecospace); 02 fisheries, 03 and 04 have none of their own (catch and effort follow the years of card 3 and the GSAs of card 1)."),
      uiOutput("steps_check")),
    fluidRow(
      column(5,
        actionButton("run", "Run pipeline", class = "btn-primary btn-lg", icon = icon("play")),
        actionButton("stop", "Stop", class = "btn-outline-danger ms-1", icon = icon("stop")),
        tags$div(class = "alert alert-secondary py-1 px-2 mt-2 mb-2 small",
          tags$strong("Run time: "), "01-04 + 06 about 10-30 min; the first run on a new computer up to about 70 min ",
          "(it downloads and caches bathymetry, FishBase/SeaLifeBase and taxonomy). ",
          "05 environment: the first run downloads several GB from Copernicus and can take a few hours; ",
          "later runs about 15 min. Internet needed. Keep this page and R open until it finishes."),
        uiOutput("run_progress"),
        tags$style(HTML("#run_status { font-size: .9rem; line-height: 1.35; max-height: 460px; overflow-y: auto; white-space: pre-wrap; background: #0f172a; color: #e2e8f0; border-radius: 8px; padding: .7rem .9rem; }")),
        tags$script(HTML("$(document).on('shiny:value', function(e) { if (e.name === 'run_status') setTimeout(function() { var el = document.getElementById('run_status'); if (el) el.scrollTop = el.scrollHeight; }, 50); });")),
        verbatimTextOutput("run_status")),
      column(7,
        tags$div(class = "d-flex justify-content-between align-items-center mb-1",
          tags$strong("Settings block"),
          tags$div(
            tags$button(type = "button", id = "wm-copy", class = "btn btn-sm btn-outline-secondary", "Copy"),
            downloadButton("dl_config", "Download .R", class = "btn-sm btn-outline-secondary"))),
        fileInput("settings_upload", NULL, accept = c(".R", ".r"), width = "100%", buttonLabel = "Load settings (.R)",
                  placeholder = "a settings file from 'Download .R': sets the inputs above again"),
        textOutput("config_text", container = function(...) tags$pre(class = "wm-config", ...))))),

  ## Results ---------------------------------------------------------------
  tags$div(id = "wm-results-card"),
  .card("7", "Results", "\U0001F4CA",
    tags$div(class = "mb-2",
      selectInput("results_run", "Show the results of", choices = NULL, width = "100%"),
      tags$div(class = "wm-help", "Each set of inputs (area, years, FG table) has its own output folder: the default inputs (GSAs 1-12, Ecopath 1994-1996, Ecosim 1995-2023, FG_WMed_2026.csv) in the main output folder, any other in runs/<area>__EP<years>_TS<years>. Runs with different inputs never overwrite each other; the same inputs again replace their own results."),
      uiOutput("results_run_note")),
    tags$div(class = "wm-downloads mb-3",
      tags$strong("Download the outputs: "),
      downloadButton("dl_workbook", "Ecopath/Ecosim inputs (.xlsx)", class = "btn-sm btn-primary"),
      downloadButton("dl_diet", "Diet matrices (.xlsx)", class = "btn-sm btn-outline-primary"),
      downloadButton("dl_review", "REVIEW tables (.zip)", class = "btn-sm btn-outline-secondary"),
      downloadButton("dl_all", "All tables (.zip)", class = "btn-sm btn-outline-secondary"),
      downloadButton("dl_logs", "Logs of the last run (.zip)", class = "btn-sm btn-outline-secondary"),
      downloadButton("dl_mgmt", "Management measures (.zip)", class = "btn-sm btn-outline-secondary"),
      uiOutput("dl_info", inline = TRUE)),
    tags$div(class = "wm-ewe border rounded p-2 mb-3",
      tags$strong("EwE import files"), tags$span(class = "wm-help ms-2", "the Ecopath inputs in the layout and names of EwE's own export, ready to import in EwE"),
      div(class = "d-flex flex-wrap align-items-end gap-3 mt-1",
          textInput("ewe_model", "Model name (start of the file names)", value = "Western_Mediterranean_Sea", width = "280px"),
          radioButtons("ewe_fmt", "Format", inline = TRUE, choices = c("csv files (.zip)" = "csv", "One xlsx" = "xlsx"), selected = "csv"),
          radioButtons("ewe_dec", "Decimal separator (csv)", inline = TRUE, choices = c("Comma 0,5 (columns ;)" = ",", "Point 0.5 (columns ,)" = "."), selected = ","),
          tags$div(class = "mb-3", downloadButton("dl_ewe", "Download EwE files", class = "btn-sm btn-primary"))),
      tags$div(class = "wm-help", "Tables: Basic_input, Diet_composition, Landings, Discards, Definition_of_fleets, Pedigree, Traits (e.g. Western_Mediterranean_Sea-Basic_input.csv). Use the decimal separator EwE uses on the computer that runs it (comma for Spanish, French or Italian settings; then columns are separated by \";\"). Text in double quotes, UTF-8. Multi-stanza groups (e.g. European hake juv. + adult) get their stanza row, Z as Total mortality and their own Q/B; the Stanzas file lists what EwE\u2019s multi-stanza form asks for (age at start, Z, K, Wmat/Winf, BA/B, leading stanza). Pedigree: the pipeline's confidence index (0-1) of each input, -1 when not set. The pipeline also writes these files at the end of each run, to the output folder ewe_import/.")),
    uiOutput("run_summary"),
    tags$div(class = "wm-help mb-2", tags$strong("FGs with high F"), " are only reported, never changed: F above 1, or above the highest F in the stock assessments of the FG's species. Each one gets a recommendation in high_F_REVIEW.csv (e.g. a trawl survey that hardly samples the group, missing catchability (card 4), or catch to check)."),
    tags$h4(id = "wm-results-explorers", class = "mt-3 mb-2", "Results explorers"),
    tags$div(class = "wm-help mb-2", "Each explorer opens on click and closes on its own: survey hauls, FG series, fleets, diets, Ecospace driver maps and response functions of the run shown above."),
    tags$details(class = "card mb-3", id = "wm-haul-map-box",
      tags$summary(class = "card-header py-2", tags$strong("Survey hauls explorer")),
      tags$div(class = "wm-help px-3 pt-2", "MEDITS density in each haul, by year: zoom, move and filter."),
      tags$div(class = "card-body py-2",
        div(class = "d-flex flex-wrap align-items-end gap-3",
            selectInput("hm_fg", "Functional group", choices = NULL, width = "300px"),
            selectInput("hm_sp", "Species", choices = c("All species of the FG" = ""), width = "280px"),
            radioButtons("hm_q", "Density", inline = TRUE, choices = c("With q" = "q", "Without q (raw)" = "raw"), selected = "q"),
            checkboxInput("hm_zero", "Show hauls without it", TRUE)),
        div(class = "d-flex flex-wrap align-items-end gap-3",
            div(style = "min-width:320px; flex:1;", sliderInput("hm_year", "Years (drag both ends for a range; same year twice = one year)", min = 1994, max = 2023, value = c(1995, 1995), step = 1, sep = "", width = "100%",
                                                                 animate = animationOptions(interval = 1500, loop = FALSE))),
            checkboxInput("hm_all_years", "All years together", FALSE),
            div(style = "min-width:260px;", sliderInput("hm_depth", "Depth (m)", min = 0, max = 800, value = c(0, 800), step = 10, width = "100%")),
            selectizeInput("hm_gsa", "GSAs", choices = NULL, multiple = TRUE, width = "220px", options = list(placeholder = "all"))),
        tags$div(id = "wm-haul-map", style = "height: 520px; border-radius: 6px; border: 1px solid #c7d3dc; background: #dbe8f1;"),
        uiOutput("hm_info"),
        plotOutput("hm_trend", height = "180px"),
        tags$div(class = "wm-help", "Each circle is a haul: area ∝ density (t/km² swept), colour on one log scale for all years of the FG or species, so the years can be compared (press ▶ under the year slider to play them). Grey dots: hauls without it. Dashed lines: GSA boundaries; land from Natural Earth (shown also without internet). Click a haul for its density and its species. With q = the density used by the estimates (raw / q); without q = what the trawl caught. Outlier hauls removed by the pipeline are not shown. The line below: mean density per haul each year for the hauls in the filter, with the selected year marked. File: biomass/haul_density.rds (01)."))),
    tags$details(class = "card mb-3", id = "wm-ecopath-check-box",
      tags$summary(class = "card-header py-2", tags$strong("Ecopath inputs explorer")),
      tags$div(class = "wm-help px-3 pt-2", "The Ecopath inputs of the workbook, one row per FG, with what EwE will derive from them (catch, F, predation, EE, P/Q) and a flag for anything that looks odd. Red: EwE cannot balance the group as it is (EE above 1, catch above production, diet not summing to 1, missing values); yellow: unusual (P/Q, biomass, cannibalism). Nothing is changed. Limits: CHECK_LIMITS in lib_ecopath_checks.R."),
      tags$div(class = "card-body py-2",
        div(class = "d-flex flex-wrap align-items-center gap-3",
            checkboxInput("ec_flagged", "Only groups with a flag", TRUE),
            downloadButton("dl_ecopath_checks", "Download the table (csv)", class = "btn-sm btn-outline-secondary")),
        uiOutput("ec_summary"),
        tags$div(style = "overflow-x:auto", DT::DTOutput("ec_table")),   # scrolls sideways without DataTables scrollX, which fails inside a closed card
        tags$div(class = "wm-help mt-1", "Columns: B biomass (t/km\u00b2), PB and QB (/year), PQ = P/B / Q/B, catch = landings + discards (t/km\u00b2/year), F = catch / B, EE = (predation + catch) / production, EE_pred and EE_fish its two parts, EE_cause why EE is above 1 (predation, catch or both) and what_to_check where to look, diet_sum the FG's diet column, main_predators who eats most of a group with EE above 1."))),
    tags$details(class = "card mb-3", id = "wm-mgmt-box",
      tags$summary(class = "card-header py-2", tags$strong("Fisheries management measures explorer")),
      tags$div(class = "wm-help px-3 pt-2", "Spatial measures in force at any time between the two years (EU, GFCM and national acts, data/management_measures/): closures, depth and coastal limits, fisheries restricted areas. Choosing a country keeps the measures that apply to its fleets and zooms to its GSAs (outlined). Click an area for the measure and its legal reference."),
      tags$div(class = "card-body py-2",
        div(class = "d-flex flex-wrap align-items-end gap-3 mb-2",
            tags$div(style = "min-width:300px;", tags$label(class = "form-label mb-0", "Years: ", tags$b(id = "mg_year_lab", "1995\u20132026")),
                     tags$div(class = "d-flex gap-2 align-items-center",
                              tags$small("from"), tags$input(id = "mg_y1", type = "range", min = 1995, max = 2026, value = 1995, step = 1, class = "form-range"),
                              tags$small("to"), tags$input(id = "mg_y2", type = "range", min = 1995, max = 2026, value = 2026, step = 1, class = "form-range"))),
            tags$div(tags$label(class = "form-label mb-0", `for` = "mg_country", "Country"),
                     tags$select(id = "mg_country", class = "form-select form-select-sm",
                                 tags$option(value = "", "all"), tags$option(value = "ES", "Spain"), tags$option(value = "FR", "France"),
                                 tags$option(value = "IT", "Italy"), tags$option(value = "MA", "Morocco"), tags$option(value = "DZ", "Algeria"),
                                 tags$option(value = "TN", "Tunisia"))),
            tags$div(tags$label(class = "form-label mb-0", `for` = "mg_gear", "Gear"),
                     tags$select(id = "mg_gear", class = "form-select form-select-sm",
                                 tags$option(value = "", "all"), tags$option(value = "OTB|PTB|TBB", "bottom trawls (OTB, PTB, TBB)"),
                                 tags$option(value = "OTM|PTM", "midwater trawls (OTM, PTM)"), tags$option(value = "PS|SB|SV", "seines (PS, SB, SV)"),
                                 tags$option(value = "LLS|LLD", "longlines (LLS, LLD)"), tags$option(value = "GNS|GTR", "nets (GNS, GTR)"),
                                 tags$option(value = "DRB", "dredges (DRB)"))),
            tags$div(tags$label(class = "form-label mb-0", `for` = "mg_type", "Restriction"),
                     tags$select(id = "mg_type", class = "form-select form-select-sm",
                                 tags$option(value = "", "all"), tags$option(value = "full", "full prohibition (permanent)"),
                                 tags$option(value = "seasonal", "seasonal closure"), tags$option(value = "cap", "effort cap"),
                                 tags$option(value = "habitat", "habitat (seagrass)"))),
            tags$div(tags$label(class = "form-label mb-0", `for` = "mg_pa_type",
                                tags$input(type = "checkbox", id = "mg_pa_on", checked = NA, style = "margin-right:4px"), "Protected areas"),
                     tags$select(id = "mg_pa_type", class = "form-select form-select-sm",
                                 tags$option(value = "", "all"), tags$option(value = "no-take MPA", "no-take MPA"),
                                 tags$option(value = "partially protected MPA", "partially protected MPA"),
                                 tags$option(value = "area of interest / other designation", "areas of interest / other designations"),
                                 tags$option(value = "strict", "IUCN Ia, Ib, II"), tags$option(value = "natura", "Natura 2000 (EU)"),
                                 tags$option(value = "national", "national designations"), tags$option(value = "international", "regional and international (SPAMI, Ramsar...)")))),
        tags$div(id = "wm-mgmt-map", style = "height: 540px; border-radius: 6px; border: 1px solid #c7d3dc; background: #dbe8f1;"),
        tags$div(id = "wm-mgmt-info", class = "wm-help mt-1"),
        tags$div(class = "d-flex flex-wrap gap-3 align-items-end mt-2",
          tags$div(selectInput("mg_grid", "Grid of the maps", choices = c("Model grid" = ""), width = "260px")),
          tags$div(selectInput("mg_val", "Cell value", c("1 inside / 0 outside (cell centre)" = "binary", "Fraction of the cell inside" = "cover"), width = "250px")),
          tags$div(selectInput("mg_by", "One map per", c("Gear (closed to that gear)" = "gear", "Area" = "area", "Selection (any restriction)" = "all"), width = "230px")),
          tags$div(downloadButton("dl_mg_asc", "Areas shown as ASCII maps (.zip)", class = "btn-sm btn-outline-primary mb-3"))),
        tags$div(class = "wm-help", "The maps hold the areas shown on the map above (years, country, gear and restriction filters). On the model grid they line up with the Ecospace base map (land = 0); use them as MPA maps in Ecospace. Seasonal closures and caps are drawn as areas too: the README in the zip lists each area with its restriction type."),
        tags$div(class = "wm-help", "Solid outline: permanent; dashed: seasonal (months set by each country). Areas are drawn from the rules of each act on the coastline (Natural Earth, simplified) and the EMODnet 1 arc-min bathymetry, inside GSAs 1-11; legal coordinates where the act gives them (Gulf of Lion FRA). Seagrass from the habitat map of the model (EUSeaMap modelled habitats): present-day extent, also for earlier years. Areas overlap: the sum of areas is not the protected area. Update after editing the tables: source(\"WMed-EwEbuilder/make_management_footprints.R\"). Download all tables: Results card, Management measures (.zip)."))),
    tags$details(class = "card mb-3", id = "wm-fg-explorer",
      tags$summary(class = "card-header py-2", tags$strong("FG explorer")),
      tags$div(class = "wm-help px-3 pt-2", "One group's Ecosim series from the workbook."),
      tags$div(class = "card-body py-2",
        div(class = "d-flex flex-wrap align-items-center gap-3",
            selectInput("fg_explore", NULL, choices = NULL, width = "420px"),
            radioButtons("fg_explore_scale", NULL, inline = TRUE,
                         choices = c("Relative to Ecopath years" = "rel", "Absolute (t/km\u00b2)" = "abs"), selected = "rel")),
        fluidRow(
          column(6, tags$div(style = "position: relative;",
            plotOutput("fg_explore_plot", height = "340px",
                       hover = hoverOpts("fg_explore_hover", delay = 80, delayType = "throttle", nullOutside = TRUE)),
            uiOutput("fg_explore_tip"))),
          column(6, tags$div(style = "position: relative;",
            plotOutput("fg_explore_plot_catch", height = "340px",
                       hover = hoverOpts("fg_explore_hover_catch", delay = 80, delayType = "throttle", nullOutside = TRUE)),
            uiOutput("fg_explore_tip_catch")))),
        uiOutput("fg_explore_info"),
        tags$h6(class = "mt-3 mb-1", "Species of this group"),
        div(class = "d-flex flex-wrap align-items-center gap-3",
            selectizeInput("fg_explore_sp", NULL, choices = NULL, multiple = TRUE, width = "420px",
                           options = list(placeholder = "Species (the 6 largest by default)", maxItems = 12)),
            radioButtons("fg_explore_sp_view", NULL, inline = TRUE,
                         choices = c("Biomass (t/km\u00b2)" = "lines", "Share of the group" = "share"), selected = "lines"),
            checkboxInput("fg_explore_sp_log", "Log scale", FALSE)),
        tags$div(style = "position: relative;",
          plotOutput("fg_explore_sp_plot", height = "420px",
                     hover = hoverOpts("fg_explore_sp_hover", delay = 80, delayType = "throttle", nullOutside = TRUE)),
          uiOutput("fg_explore_sp_tip")),
        tags$div(class = "wm-help", "Biomass density of each species per year (t/km\u00b2 of model area, with q) from the surveys, MEDITS and MEDIAS (species_density_regional_combined.csv, 01). Species with biomass from other sources (literature, stock assessments, habitat maps) have no species series: their Ecopath baseline share is in the hover box of the biomass plot above. Share of the group: each species' part of the summed survey biomass of the group each year, all species shown. Grey: the Ecopath years."),
        tags$div(class = "wm-help", "Band: survey sampling uncertainty of the index (index x (1 \u00b1 1.96 CV)), for the FGs measured by MEDITS. Grey: the Ecopath baseline years; their B (t/km\u00b2) is in the subtitle and below, with its source. Point the mouse at a year of the biomass plot to see the share of each species in the FG biomass that year (survey species from MEDITS and MEDIAS; in the Ecopath years, and for groups without a survey split, the Ecopath baseline composition from all sources). On the catches plot, the species in that year\u2019s landings or discards (STECF FDI from 2014 for Spain, France and Italy; else GFCM landings, with NEI groups as reported)."))),
    tags$details(class = "card mb-3", id = "wm-fleet-explorer",
      tags$summary(class = "card-header py-2", tags$strong("Fleet explorer")),
      tags$div(class = "wm-help px-3 pt-2", "One fleet's landings, discards and effort, or one FG's catch by fleet."),
      tags$div(class = "card-body py-2",
        div(class = "d-flex flex-wrap align-items-center gap-3",
            radioButtons("fleet_view_mode", NULL, inline = TRUE, c("One fleet: its catch by FG" = "fleet", "One FG: its catch by fleet" = "fg")),
            selectizeInput("fleet_explore", NULL, choices = NULL, multiple = TRUE, width = "520px", options = list(placeholder = "pick one or several", plugins = list("remove_button"))),
            radioButtons("fleet_view_what", NULL, inline = TRUE, c("Landings + discards" = "both", "Landings" = "L", "Discards" = "D")),
            conditionalPanel("input.fleet_view_mode == 'fg'",
              radioButtons("fleet_view_group", NULL, inline = TRUE, c("By fleet" = "fleet", "By country (all its fleets)" = "country")))),
        fluidRow(column(7, plotOutput("fleet_plot_catch", height = "460px")),
                 column(5, plotOutput("fleet_plot_effort", height = "460px"))),
        tags$div(class = "wm-help", "From the workbook of the last run (Ecopath_L and Ecopath_Di, t/km\u00b2/year in the Ecopath years) and the Ecosim effort (index, 1 = mean of the Ecopath years). Pick one or several fleets: the FGs they catch, largest first, with one colour per fleet (one fleet alone: landings and discards), and the effort of each fleet. Pick one or several FGs: the fleets that catch them (or, by country, the sum of all the fleets of each country, e.g. all Spain), one colour per FG, and the effort of the fleets that catch most."))),
    tags$details(class = "card mb-3", id = "wm-diet-explorer",
      tags$summary(class = "card-header py-2", tags$strong("Diet explorer")),
      tags$div(class = "wm-help px-3 pt-2", "The diet of a predator FG according to each source, or the whole matrix of one source."),
      tags$div(class = "card-body py-2",
        fluidRow(column(4, radioButtons("diet_view_mode", NULL, inline = TRUE, c("One predator, all sources" = "pred", "One source, whole matrix" = "matrix", "dietcalcR outputs" = "dc"))),
                 column(4, conditionalPanel("input.diet_view_mode == 'pred'", selectInput("diet_view_pred", "Predator FG", choices = NULL, width = "100%")),
                           conditionalPanel("input.diet_view_mode == 'matrix'", selectInput("diet_view_src1", "Source", choices = NULL, width = "100%"))),
                 column(4, conditionalPanel("input.diet_view_mode == 'pred'",
                                            checkboxGroupInput("diet_view_src", "Sources", inline = TRUE, choices = NULL)))),
        conditionalPanel("input.diet_view_mode == 'dc'",
          fluidRow(column(5, selectInput("diet_dc_what", "dietcalcR output", width = "100%",
                            list("Run" = c("Run summary" = "summary", "Coverage of the predator FGs" = "coverage",
                                           "Species matching (FG table \u2194 diet database)" = "matching", "FG table vs 01 biomass" = "mismatch"),
                                 "dietcalcR tables" = c("01 Studies" = "studies", "02 Diets (record scores)" = "record_scores",
                                           "03 Functional groups" = "fgs", "04 Consumers" = "consumers",
                                           "05 EwE diet matrix" = "ewe_matrix", "06 EwE diet pedigree" = "ewe_pedigree",
                                           "07 EwE diet table" = "ewe_table", "08 Matrix column sums" = "colsums"),
                                 "Steps" = c("Diet pedigree by FG (plot)" = "pedigree", "Study scores" = "study_scores",
                                           "Selected studies" = "selected", "Merged diets of the selected studies" = "merged")))),
                   column(4, selectInput("diet_dc_fg", "Functional group", choices = c("All" = ""), width = "100%")),
                   column(3, tags$div(style = "margin-top:28px", textOutput("diet_dc_n", inline = TRUE)))),
          uiOutput("diet_dc_ui")),
        conditionalPanel("input.diet_view_mode != 'dc'", uiOutput("diet_view_ui")),
        tags$div(class = "wm-help", "One predator: the share of each prey FG in its diet according to each source (prey with at least 1% in any source); \u201cModel\u201d is the matrix that goes to Ecopath, with the source it was taken from in the title. Whole matrix: predators in columns, prey in rows, darker = larger share. dietcalcR outputs: the tables dietcalcR writes in diet/dietcalc/ (its 01-08 workflow tables: studies, diets, functional groups, consumers, EwE diet matrix, pedigree, diet table and column sums; plus the run summary, scores, selected studies and merged diets), with the FG of each species from the app\u2019s FG table; pick an FG to see only its species."))),
    tags$details(class = "card mb-3", id = "wm-esp-explorer",
      tags$summary(class = "card-header py-2", tags$strong("Ecospace maps explorer")),
      tags$div(class = "wm-help px-3 pt-2", "The monthly driver maps of 05b on the Ecospace base map."),
      tags$div(class = "card-body py-2",
        fluidRow(
          column(3, selectInput("esp_view_map", "Base map", choices = NULL, width = "100%")),
          column(3, selectInput("esp_view_scen", "Historical or scenario", choices = c("Historical (Copernicus)" = "historical"), width = "100%")),
          column(3, selectInput("esp_view_var", "Variable", choices = NULL, width = "100%")),
          column(3, radioButtons("esp_view_scale", "Colour scale", inline = TRUE, width = "100%",
                                 choices = c("Same for all years" = "fixed", "This year / month" = "month"), selected = "fixed"))),
        fluidRow(
          column(6, radioButtons("esp_view_mode", NULL, inline = TRUE,
                                 choices = c("A year: its 12 months" = "year", "One month" = "month"), selected = "year")),
          column(6, radioButtons("esp_view_values", NULL, inline = TRUE,
                                 choices = c("Values" = "value", "Difference from the average year" = "anom"), selected = "value"))),
        tags$div(class = "wm-esp-slider", uiOutput("esp_view_slider"), uiOutput("esp_view_when")),
        uiOutput("esp_view_plot_ui"),
        tags$div(class = "mt-2 mb-1",
          downloadButton("dl_esp_fig", "Download this figure (.png)", class = "btn-sm btn-outline-secondary"),
          downloadButton("dl_esp_zip", "Download all the maps of this base map and scenario (.zip of .asc)", class = "btn-sm btn-outline-secondary ms-2")),
        uiOutput("esp_scen_ui"),
        tags$div(class = "wm-help", "Press \u25B6 under the slider to play the years (or months). Grey = land. Colour scales run from the 1st to the 99th percentile of the cell values (a few extreme coastal cells do not flatten the map); \u201cSame for all years” takes them over all the maps. \u201cAll habitat drivers\u201d shows depth, the dominant habitat and the share of each habitat per cell together. The changes between years are small next to the seasonal cycle, so with \u201cValues\u201d the years look alike: \u201cDifference from the average year\u201d shows each map minus the mean of that month over all years (red = warmer / higher, blue = colder / lower). The line under the single-month map is the mean of each monthly map over the water cells, with the month shown marked: the historical maps (grey) and, when there are, the climate scenarios of this base map in colour from the year after the historical series."))),
    tags$details(class = "card mb-3", id = "wm-model-inputs-explorer",
      tags$summary(class = "card-header py-2", tags$strong("Ecospace inputs of EwE models")),
      tags$div(class = "wm-help px-3 pt-2", "The Ecospace maps (.asc) of each model: the grids of this page (05b), the EwERunner models and the folders of your models next to the output folder (models/). Each map is checked against its model's depth map."),
      tags$div(class = "card-body py-2",
        fluidRow(column(5, selectInput("mi_src", "Model", choices = NULL, width = "100%")),
                 column(7, selectizeInput("mi_layer", "Map or folder of maps", choices = NULL, width = "100%"))),
        uiOutput("mi_slider"),
        uiOutput("mi_info"),
        plotOutput("mi_plot", height = "auto"),
        tags$div(class = "mt-2", downloadButton("dl_mi_asc", "Download this map (.asc)", class = "btn-sm btn-outline-secondary")),
        tags$div(class = "wm-help mt-1", "A folder with many maps is one layer in time: the slider steps through its files in name order (\u25B6 plays them). Grey = land. Colours run from the 1st to the 99th percentile of the cells. Add a model: put its folder (with its .asc maps) in models/ next to the output folder."))),
    tags$details(class = "card mb-3", id = "wm-resp-explorer",
      tags$summary(class = "card-header py-2", tags$strong("Responses explorer")),
      tags$div(class = "wm-help px-3 pt-2", "Ecospace response functions of the FGs (AquaMaps) by driver, over the driver values of the Ecospace maps."),
      tags$div(class = "card-body py-2",
    fluidRow(column(3, selectInput("resp_view_drv", "Driver", width = "100%",
                                   c("Depth" = "depth", "SST (surface temperature)" = "temp_surf", "SBT (bottom temperature)" = "temp_bot",
                                     "Salinity (surface)" = "sal_surf", "NPP" = "npp"))),
             column(5, selectizeInput("resp_view_fg", "Functional groups", choices = NULL, multiple = TRUE, width = "100%",
                                      options = list(placeholder = "all FGs with a function"))),
             column(4, checkboxInput("resp_view_hist", "Show the driver values of the Ecospace maps (grey histogram)", TRUE),
                       fluidRow(column(6, selectInput("resp_view_map", "Ecospace base map", choices = NULL, width = "100%")),
                                column(6, selectInput("resp_view_scen", "Historical or scenario", choices = c("Historical (Copernicus)" = "historical"), width = "100%"))))),
    uiOutput("resp_view_ui"),
    tags$div(class = "mt-2 mb-1",
      downloadButton("dl_resp_fig", "Download this figure (.png)", class = "btn-sm btn-outline-secondary"),
      downloadButton("dl_resp_zip", "Download the response functions (.zip of csv)", class = "btn-sm btn-outline-secondary ms-2")),
    tags$div(class = "wm-help", "Blue: AquaMaps response function (species envelopes weighted by biomass in the FG), relative habitat capacity (maximum 1) over the range EwE uses for that function (X min to X max). Grey: histogram of the mean of each monthly Ecospace driver map of 05b (one value per month: the map\u2019s mean over the water cells; depth: every water cell of the base map), scaled so the tallest bar is 1 - where the curve is high but there is no grey, the model area does not reach those conditions on average. Choosing a scenario compares the monthly means of the last 10 historical years (grey) with those of the last 10 years of the scenario (red, e.g. 2041-2050), on the same bins, with their means as dashed lines and the change in the title."))),
    tags$details(class = "card mb-3", id = "wm-models-explorer",
      tags$summary(class = "card-header py-2", tags$strong("Other EwE models of the Western Mediterranean")),
      tags$div(class = "wm-help px-3 pt-2", "Published Ecopath models in the GSAs of the model (or on their coast), whether EcoBase shares them, and which ones this run could read data from."),
      tags$div(class = "card-body py-2",
        div(class = "d-flex flex-wrap align-items-end gap-3",
            checkboxGroupInput("mod_status", NULL, inline = TRUE,
                               choices = c("Data read", "Shared, not read yet", "Not shared", "Not in EcoBase"),
                               selected = c("Data read", "Shared, not read yet", "Not shared", "Not in EcoBase")),
            downloadButton("dl_models", "Download the list (.csv)", class = "btn-sm btn-outline-secondary mb-3")),
        uiOutput("mod_info"),
        uiOutput("mod_table"),
        tags$div(class = "wm-help mt-2", "EcoBase models: the list 03b_ecobase.R saved in the last run (ecobase_model_list_full.csv), kept when the centre of the model's area lies in a GSA of the model or within 0.35\u00b0 of one. ",
                 tags$strong("Data read"), ": shared and its groups read by 03b (groups with B, P/B, Q/B, diet; FGs that take its P/B and Q/B). ",
                 tags$strong("Not shared"), ": in EcoBase, but the authors did not allow the download (ask the contact). ",
                 tags$strong("Not in EcoBase"), ": published models kept by hand in WMed-EwEbuilder/ewe_models_westmed_not_in_ecobase.csv (add rows there)."))),
    tags$div(class = "wm-results", uiOutput("results"))),

  ## Survey hauls map (Results): Leaflet, drawn from the server's
  ## Management measures explorer: Leaflet map of spatial_footprints.geojson,
  ## filtered in the page (year, country, gear, restriction); made on first open.
  tags$script(HTML(r"---(
(function () {
  var map = null, layer = null, data = null, ctry = null, gsaL = null, lastC = "", pa = null, paL = null;
  var PASTY = { 'no-take MPA': { color: '#882255', dash: null, fill: 0.35 }, 'partially protected MPA': { color: '#CC79A7', dash: null, fill: 0.22 },
                'area of interest / other designation': { color: '#56B4E9', dash: '5 4', fill: 0.12 } };
  var ISO3 = { ES: 'ESP', FR: 'FRA', IT: 'ITA', MA: 'MAR', DZ: 'DZA', TN: 'TUN', MC: 'MCO', MT: 'MLT' };
  (function reg() { if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler('wm_pa_geojson', function (t) {
      try { pa = JSON.parse(t); } catch (e) { pa = null; } if (map) draw(); }); else setTimeout(reg, 100); })();
  function keepPA(p) {                    // protected areas: designated by the end of the years shown, country, protection
    if (!document.getElementById('mg_pa_on').checked || document.getElementById('mg_type').value) return false;
    var r = yrs(); if (p.status_year && +p.status_year > r[1]) return false;
    var c = document.getElementById('mg_country').value; if (c && String(p.country || '').indexOf(ISO3[c] || c) === -1) return false;
    var t = document.getElementById('mg_pa_type').value, d = String(p.designation || ''), dt = String(p.designation_type || '');
    if (/MPA|interest/.test(t)) return p.protection === t;
    if (t === 'strict') return ['Ia', 'Ib', 'II'].indexOf(p.iucn) !== -1;
    if (t === 'natura') return /natura|community importance|special area of conservation|special protection area/i.test(d);
    if (t === 'national') return /national/i.test(dt) || (!dt && !/natura|spami|ramsar|biosphere|unesco|community importance/i.test(d));
    if (t === 'international') return /international|regional/i.test(dt) || /spami|ramsar|biosphere|unesco|pelagos/i.test(d);
    return true;
  }
  function popupPA(p) {
    return '<div style="max-width:320px;font-size:12px"><b>' + esc(p.name) + '</b><br>' + esc(p.designation) +
      (p.designation_type ? ' (' + esc(p.designation_type) + ')' : '') + '<br><b>Protection:</b> ' + esc(p.protection) + '<br><b>IUCN:</b> ' + esc(p.iucn || 'not reported') +
      ' &middot; <b>no-take:</b> ' + esc(p.no_take) + '<br><b>Designated:</b> ' + esc(p.status_year || '?') + ' &middot; <b>Country:</b> ' + esc(p.country) +
      '<br><b>Area:</b> ' + esc(p.area_km2) + ' km&sup2;<br><span style="color:#6B6B6B">Source: ' + esc(p.source) + ' (' + esc(p.pa_id) + ')</span></div>';
  }
  var GSA_OF = { ES: [1, 2, 5, 6], MA: [3], DZ: [4], FR: [7, 8], IT: [9, 10, 11], TN: [12] };   // GFCM GSAs of each coastal country
  var STY = { full: { color: '#D55E00', dash: null }, seasonal: { color: '#E69F00', dash: '6 4' },
              cap: { color: '#0072B2', dash: null }, habitat: { color: '#009E73', dash: null } };
  function kind(p) {
    var t = (p.restriction_type || '').toLowerCase();
    if (t.indexOf('seasonal') !== -1) return 'seasonal';
    if (t.indexOf('cap') !== -1) return 'cap';
    if ((p.rule_type || p.spatial_id || '').indexOf('SR00') === 0 && /seagrass/i.test(p.area_name || '')) return 'habitat';
    return 'full';
  }
  function yrs() { var a = +document.getElementById('mg_y1').value, b = +document.getElementById('mg_y2').value; return [Math.min(a, b), Math.max(a, b)]; }
  function yr(d, end) { if (!d) return end ? 9999 : -9999; var y = parseInt(String(d).slice(0, 4), 10); return isNaN(y) ? (end ? 9999 : -9999) : y; }
  function esc(x) { return String(x == null ? '' : x).replace(/[&<>"]/g, function (c) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]; }).replace(/\|/g, ', '); }
  function keep(p) {
    var r = yrs();
    if (yr(p.start_date, false) > r[1] || yr(p.end_date, true) < r[0]) return false;   // in force at some time in [from, to]
    var c = document.getElementById('mg_country').value; if (c && ('|' + (p.country || '') + '|').indexOf('|' + c + '|') === -1) return false;
    var g = document.getElementById('mg_gear').value;
    if (g && !g.split('|').some(function (k) { return ('|' + (p.restricted_gear || '') + '|').indexOf('|' + k + '|') !== -1; })) return false;
    var t = document.getElementById('mg_type').value; if (t && kind(p) !== t) return false;
    return true;
  }
  function popup(p) {
    var now = new Date().getFullYear(), active = yr(p.end_date, true) >= now;
    return '<div style="max-width:340px;font-size:12px"><b>' + esc(p.measure_name) + '</b><br>' +
      '<span style="color:' + (active ? '#1a7f37' : '#6B6B6B') + ';font-weight:600">' + (active ? 'In force now' : 'Historical (ended ' + esc(p.end_date) + ')') + '</span><br>' +
      '<b>Area:</b> ' + esc(p.area_name) + ' (' + esc(p.area_km2) + ' km&sup2;)<br>' +
      '<b>Authority:</b> ' + esc(p.management_authority) + ' &middot; <b>binding:</b> ' + esc(p.legally_binding) + '<br>' +
      '<b>Country:</b> ' + esc(p.country) + ' &middot; <b>GSA:</b> ' + esc(p.gsa) + '<br>' +
      '<b>Fleets:</b> ' + esc(p.fleet) + '<br><b>Gears:</b> ' + esc(p.restricted_gear) + '<br>' +
      '<b>Species:</b> ' + esc(p.target_species) + '<br>' +
      '<b>From</b> ' + esc(p.start_date) + ' <b>to</b> ' + (p.end_date ? esc(p.end_date) : 'in force') + ' &middot; ' + esc(p.temporal_scope) + '<br>' +
      '<b>Restriction:</b> ' + esc(p.restriction_type) + ': ' + esc(p.restriction_description) + '<br>' +
      '<b>Legal text:</b> ' + esc(p.measure_description) + '<br>' +
      '<b>Reference:</b> ' + esc(p.regulation_reference) + ', ' + esc(p.legal_reference) + '<br>' +
      (p.official_source_url ? '<a href="' + esc(p.official_source_url) + '" target="_blank" rel="noopener">Official source</a><br>' : '') +
      '<span style="color:#6B6B6B">Geometry: ' + esc(p.geometry_source) + ' (confidence ' + esc(p.geometry_confidence) + ')</span></div>';
  }
  function draw() {
    if (!map) return;
    var r = yrs(); document.getElementById('mg_year_lab').textContent = r[0] === r[1] ? String(r[0]) : r[0] + '\u2013' + r[1];
    if (layer) map.removeLayer(layer);
    var n = 0, area = 0, ids = [];
    layer = L.geoJSON(data, {
      filter: function (f) { var k = keep(f.properties); if (k) { n++; area += +f.properties.area_km2 || 0; ids.push(f.properties.spatial_id); } return k; },
      style: function (f) { var s = STY[kind(f.properties)]; return { color: s.color, weight: 1.6, dashArray: s.dash, fillColor: s.color, fillOpacity: 0.25 }; },
      onEachFeature: function (f, l) { l.bindPopup(popup(f.properties), { maxWidth: 360 });
        l.bindTooltip(esc(f.properties.area_name), { sticky: true }); }
    }).addTo(map);
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('mg_kept', ids.length ? ids : ['none'], { priority: 'event' });
    if (paL) map.removeLayer(paL);
    var npa = 0, pids = [];
    if (pa) paL = L.geoJSON(pa, {
      filter: function (f) { var k = keepPA(f.properties); if (k) { npa++; pids.push(f.properties.pa_id); } return k; },
      style: function (f) { var s = PASTY[f.properties.protection] || PASTY['partially protected MPA'];
        return { color: s.color, weight: 1.4, dashArray: s.dash, fillColor: s.color, fillOpacity: s.fill }; },
      onEachFeature: function (f, l) { l.bindPopup(popupPA(f.properties), { maxWidth: 340 }); l.bindTooltip(esc(f.properties.name), { sticky: true }); }
    }).addTo(map);
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('mg_pa_kept', pids.length ? pids : ['none'], { priority: 'event' });
    document.getElementById('wm-mgmt-info').textContent = n + ' area(s) shown' + (n ? ' (overlapping; listed areas sum to ' + Math.round(area).toLocaleString() + ' km\u00b2, not the protected area)' : '') + '; ' +
      (pa ? npa + ' marine protected area(s)' : 'no protected areas yet: put WDPA or MAPAMED downloads in pCloud data/Complementary data/protected_areas/') + '.';
    var c = document.getElementById('mg_country').value;
    if (ctry) ctry.setStyle(function (f) { var on = c && f.properties.iso2 === c;
      return { color: on ? '#7a3e0c' : '#8a8170', weight: on ? 2.2 : 0.8, fill: false }; });
    var g = GSA_OF[c] || [];                 // the country's GSAs: outlined, and the map zooms to them
    if (gsaL) gsaL.setStyle(function (f) { var on = g.indexOf(+f.properties.gsa_num) !== -1;
      return { color: '#0b4f6c', weight: on ? 2.4 : 1, dashArray: on ? null : '5 4', fill: false }; });
    if (c !== lastC) {                       // zoom only when the country changes, not on every filter
      lastC = c;
      var bb = null;
      if (gsaL && g.length) gsaL.eachLayer(function (l) { if (g.indexOf(+l.feature.properties.gsa_num) !== -1) bb = bb ? bb.extend(l.getBounds()) : L.latLngBounds(l.getBounds().getSouthWest(), l.getBounds().getNorthEast()); });
      if (!c) map.setView([40, 4], 5);
      else if (bb && bb.isValid()) map.fitBounds(bb, { padding: [15, 15] });
      else if (ctry) ctry.eachLayer(function (l) { if (l.feature.properties.iso2 === c) map.fitBounds(l.getBounds(), { padding: [20, 20] }); });
    }
  }
  function ensure() {
    if (map) return true;
    var box = document.getElementById('wm-mgmt-box');
    if (typeof L === 'undefined' || !document.getElementById('wm-mgmt-map') || !box || !box.open) return false;
    try { data = JSON.parse(document.getElementById('wm-mgmt-geojson').textContent); } catch (e) { data = null; }
    if (!data) { document.getElementById('wm-mgmt-map').innerHTML = '<div style="padding:1rem">No spatial_footprints.geojson yet: run source("WMed-EwEbuilder/make_management_footprints.R") from the repository folder.</div>'; return false; }
    map = L.map('wm-mgmt-map', { zoomSnap: 0.25 }).setView([40, 4], 5);
    map.createPane('mgBorders'); map.getPane('mgBorders').style.zIndex = 390; map.getPane('mgBorders').style.pointerEvents = 'none';
    var ocean = L.tileLayer('https://server.arcgisonline.com/ArcGIS/rest/services/Ocean/World_Ocean_Base/MapServer/tile/{z}/{y}/{x}', { attribution: 'Tiles &copy; Esri - GEBCO, NOAA, Garmin', maxNativeZoom: 10, maxZoom: 15 }).addTo(map);
    var osm = L.tileLayer('https://tile.openstreetmap.org/{z}/{x}/{y}.png', { attribution: '&copy; OpenStreetMap contributors', maxZoom: 15 });
    L.control.layers({ 'Ocean (Esri)': ocean, 'Detailed coast (OpenStreetMap)': osm }, null, { position: 'topright', collapsed: true }).addTo(map);
    map.setMaxZoom(15);
    map.createPane('mgLand'); map.getPane('mgLand').style.zIndex = 380;
    try { var land = JSON.parse(document.getElementById('wm-land-geojson').textContent);   // coarse coast: only when zoomed out (small islands such as the Medes are not in it)
      if (land) { var landL = L.geoJSON(land, { pane: 'mgLand', interactive: false, style: { color: '#7a7466', weight: 0.6, fillColor: '#e9e4d8', fillOpacity: 1 } }).addTo(map);
        var landZ = function () { if (map.getZoom() >= 8) { if (map.hasLayer(landL)) map.removeLayer(landL); } else if (!map.hasLayer(landL)) landL.addTo(map); };
        map.on('zoomend', landZ); } } catch (e) {}
    try { var gsa = JSON.parse(document.getElementById('wm-gsa-geojson').textContent);
      if (gsa) gsaL = L.geoJSON(gsa, { interactive: false, style: { color: '#0b4f6c', weight: 1, dashArray: '5 4', fill: false } }).addTo(map); } catch (e) {}
    try { var cg = JSON.parse(document.getElementById('wm-countries-geojson').textContent);   // country borders and names
      if (cg) { ctry = L.geoJSON(cg, { pane: 'mgBorders', interactive: false, style: { color: '#8a8170', weight: 0.8, fill: false } }).addTo(map);
        var MAIN = ['ES', 'FR', 'IT', 'MA', 'DZ', 'TN'];
        cg.features.forEach(function (f) { var p = f.properties, big = MAIN.indexOf(p.iso2) !== -1;
          L.marker([p.label_lat, p.label_lon], { interactive: false, pane: 'mgBorders',
            icon: L.divIcon({ className: 'wm-ctry-lab' + (big ? '' : ' wm-ctry-small'), html: esc(p.name), iconSize: null }) }).addTo(map); }); } } catch (e) {}
    var lg = L.control({ position: 'bottomright' });
    lg.onAdd = function () { var d = L.DomUtil.create('div', 'wm-legend');
      d.innerHTML = '<i style="background:#D55E00"></i>Full prohibition<br><i style="background:#E69F00"></i>Seasonal closure (dashed)<br>' +
                    '<i style="background:#009E73"></i>Habitat (seagrass)<br><i style="background:#0072B2"></i>Effort cap (FRA)<br><b style="font-weight:600">Protected areas (WDPA, MAPAMED)</b><br><i style="background:#882255"></i>No-take MPA<br><i style="background:#CC79A7"></i>Partially protected MPA<br><i style="background:#56B4E9"></i>Area of interest / other designation (dashed)'; return d; };
    lg.addTo(map);
    setTimeout(function () { map.invalidateSize(); }, 50);
    return true;
  }
  document.addEventListener('toggle', function (e) { if (e.target && e.target.id === 'wm-mgmt-box' && e.target.open) { if (ensure()) draw(); } }, true);
  ['mg_y1', 'mg_y2', 'mg_country', 'mg_gear', 'mg_type', 'mg_pa_on', 'mg_pa_type'].forEach(function (id) {
    document.addEventListener('input', function (e) { if (e.target && e.target.id === id) draw(); });
    document.addEventListener('change', function (e) { if (e.target && e.target.id === id) draw(); });
  });
})();
)---")),
  ## "wm_haul_map" message; created when its box is first opened.
  tags$script(HTML(r"---(
(function () {
  var map = null, layer = null, legend = null, pending = null, fitted = false;
  var st = document.createElement('style');
  st.textContent = '.wm-gsa-lab{font:600 11px/1 system-ui,sans-serif;color:#0b4f6c;white-space:nowrap;' +
    'text-shadow:0 0 3px #fff,0 0 3px #fff;transform:translate(-50%,-50%);}';
  document.head.appendChild(st);
  var STOPS = [[68,1,84],[59,82,139],[33,145,140],[94,201,98],[253,231,37]];
  function col(t) {
    t = Math.max(0, Math.min(1, t)) * (STOPS.length - 1);
    var i = Math.min(Math.floor(t), STOPS.length - 2), f = t - i, a = STOPS[i], b = STOPS[i + 1];
    return 'rgb(' + [0,1,2].map(function (k) { return Math.round(a[k] + f * (b[k] - a[k])); }).join(',') + ')';
  }
  function fmt(v) { return v >= 100 ? v.toFixed(0) : v >= 1 ? v.toPrecision(3) : v.toPrecision(2); }
  function visible() { var b = document.getElementById('wm-haul-map-box'); return b && b.open; }
  function ensure() {
    if (map) return true;
    if (typeof L === 'undefined' || !document.getElementById('wm-haul-map') || !visible()) return false;
    map = L.map('wm-haul-map', { zoomSnap: 0.25 });
    var base = L.tileLayer('https://server.arcgisonline.com/ArcGIS/rest/services/Ocean/World_Ocean_Base/MapServer/tile/{z}/{y}/{x}', {
      attribution: 'Tiles &copy; Esri - GEBCO, NOAA, Garmin', maxZoom: 10 }).addTo(map);
    var fails = 0;
    base.on('tileerror', function () { if (++fails === 3) { map.removeLayer(base);
      L.tileLayer('https://tile.openstreetmap.org/{z}/{x}/{y}.png', { attribution: '&copy; OpenStreetMap contributors', maxZoom: 12 }).addTo(map); } });
    map.setView([40, 4], 5);
    // land (always drawn, also offline) and the GSA boundaries with their numbers
    map.createPane('wmLand'); map.getPane('wmLand').style.zIndex = 380;
    map.createPane('wmGsa');  map.getPane('wmGsa').style.zIndex = 390;
    try {
      var land = JSON.parse(document.getElementById('wm-land-geojson').textContent);
      if (land) L.geoJSON(land, { pane: 'wmLand', interactive: false,
        style: { color: '#7a7466', weight: 0.6, fillColor: '#e9e4d8', fillOpacity: 1 } }).addTo(map);
    } catch (e) {}
    try {
      var gsa = JSON.parse(document.getElementById('wm-gsa-geojson').textContent);
      if (gsa) {
        var gl = L.geoJSON(gsa, { pane: 'wmGsa', interactive: false,
          style: { color: '#0b4f6c', weight: 1.2, dashArray: '5 4', fill: false } }).addTo(map);
        var seen = {};
        gl.eachLayer(function (l) {
          var g = l.feature.properties.gsa_num;
          if (seen[g]) return; seen[g] = true;
          var lp = window.wmLabelPoint ? window.wmLabelPoint(l.feature.geometry) : null;
          L.marker(lp ? [lp[1], lp[0]] : l.getBounds().getCenter(), { interactive: false, pane: 'wmGsa',
            icon: L.divIcon({ className: 'wm-gsa-lab', html: 'GSA ' + g, iconSize: null }) }).addTo(map);
        });
      }
    } catch (e) {}
    legend = L.control({ position: 'bottomright' });
    legend.onAdd = function () { var d = L.DomUtil.create('div', 'wm-legend'); d.id = 'wm-haul-legend'; return d; };
    legend.addTo(map);
    return true;
  }
  function draw(m) {
    pending = m;
    if (!ensure()) return;
    if (layer) map.removeLayer(layer);
    layer = L.featureGroup();
    var l0 = Math.log10(m.vmin), l1 = Math.log10(m.vmax), idx = [], n = (m.lat || []).length;
    for (var i = 0; i < n; i++) idx.push(i);
    idx.sort(function (a, b) { return m.d[a] - m.d[b]; });       // big circles on top
    idx.forEach(function (i) {
      var d = m.d[i], o;
      if (!(d > 0)) {
        if (!m.zero) return;
        o = { radius: 2, stroke: false, fillColor: '#7d8b96', fillOpacity: 0.55 };
      } else {
        var t = (Math.log10(d) - l0) / ((l1 - l0) || 1);
        o = { radius: 3 + 11 * Math.sqrt(Math.min(d / m.vmax, 1)), color: '#1f2a33', weight: 0.5, fillColor: col(t), fillOpacity: 0.85 };
      }
      L.circleMarker([m.lat[i], m.lon[i]], o).bindPopup(m.tip[i]).addTo(layer);
    });
    layer.addTo(map);
    if (!fitted && n) { map.fitBounds(layer.getBounds(), { padding: [12, 12] }); fitted = true; }
    var lg = document.getElementById('wm-haul-legend');
    if (lg) lg.innerHTML = '<div style="font-weight:600;margin-bottom:3px">' + m.label + '</div>' +
      '<div style="width:170px;height:10px;border:1px solid #000;background:linear-gradient(to right,' +
      [0, .25, .5, .75, 1].map(col).join(',') + ')"></div>' +
      '<div style="display:flex;justify-content:space-between;width:172px;font-size:11px"><span>' + fmt(m.vmin) +
      '</span><span>' + fmt(Math.sqrt(m.vmin * m.vmax)) + '</span><span>' + fmt(m.vmax) + '+</span></div>' +
      (m.zero ? '<div style="margin-top:3px"><i style="background:#7d8b96;border-radius:50%;width:8px;height:8px;display:inline-block;margin-right:4px"></i>without it</div>' : '');
  }
  document.addEventListener('toggle', function (e) {
    if (e.target && e.target.id === 'wm-haul-map-box' && e.target.open)
      setTimeout(function () { if (ensure()) { map.invalidateSize(); if (pending) draw(pending); } }, 50);
  }, true);
  function reg() { Shiny.addCustomMessageHandler('wm_haul_map', draw); }
  if (window.Shiny && Shiny.addCustomMessageHandler) reg(); else $(document).on('shiny:connected', reg);
})();
)---")),
  ## Run status that stays in view (bottom right): where the Run button is,
  ## and while a run goes, which script and how long; click = go to the
  ## Run card (or to the Results when finished).
  uiOutput("run_pill"),
  tags$style(HTML("
    #run_pill { position: fixed; right: 18px; bottom: 18px; z-index: 1060; }
    .wm-pill { display: inline-flex; align-items: center; gap: .55rem; padding: .6rem 1.05rem; border-radius: 999px; font-weight: 600;
               box-shadow: 0 4px 14px rgba(16,42,67,.28); cursor: pointer; text-decoration: none !important; font-size: .98rem; }
    .wm-pill-idle { background: #0d6efd; color: #fff !important; }
    .wm-pill-running { background: #0b4f6c; color: #fff !important; }
    .wm-pill-done { background: #198754; color: #fff !important; }
    .wm-pill-error { background: #dc3545; color: #fff !important; }
    .wm-pill .spinner-border { width: 1.05rem; height: 1.05rem; border-width: .17em; }
    @keyframes wmPulse { 0% { box-shadow: 0 0 0 0 rgba(13,110,253,.7); } 70% { box-shadow: 0 0 0 18px rgba(13,110,253,0); } 100% { box-shadow: 0 0 0 0 rgba(13,110,253,0); } }
    .wm-pulse { animation: wmPulse 1.2s ease-out 3; }
  ")),
  tags$script(HTML("
    $(document).on('click', '.wm-pill', function (e) {
      e.preventDefault();
      var t = document.getElementById($(this).data('target') || 'wm-card-6');
      if (t) t.scrollIntoView({ behavior: 'smooth', block: 'start' });
      if (($(this).data('target') || 'wm-card-6') === 'wm-card-6') {
        var b = document.getElementById('run');
        if (b) { b.classList.remove('wm-pulse'); void b.offsetWidth; b.classList.add('wm-pulse'); }
      }
    });
  ")),
  tags$script(type = "application/json", id = "wm-gsa-geojson", HTML(.gsa_geojson)),
  tags$script(type = "application/json", id = "wm-land-geojson", HTML(.land_geojson)),
  tags$script(type = "application/json", id = "wm-mgmt-geojson", HTML(.mgmt_geojson)),
  tags$script(type = "application/json", id = "wm-countries-geojson", HTML(.countries_geojson)),
  tags$script(HTML(r"---(
(function () {
  var UNSURVEYED = [3, 4, 12];
  function checked() {
    return $('input[name="gsas"]:checked').map(function () { return +this.value; }).get();
  }
  function setGsas(list) {
    var boxes = $('input[name="gsas"]');
    boxes.each(function () { $(this).prop('checked', list.indexOf(+this.value) !== -1); });
    boxes.first().trigger('change');
  }
  // --- 3D map (MapLibre GL): EMODnet bathymetry draped over seafloor and
  // land relief (AWS open terrain tiles, terrarium encoding, bathymetry
  // included), tilted and fitted to the GSAs. Same behaviour as the flat
  // Leaflet map below, which is used when MapLibre or WebGL is not available.
  function loadGL(cb) {
    var done = false; function fin(ok) { if (!done) { done = true; cb(ok); } }
    var css = document.createElement('link'); css.rel = 'stylesheet';
    css.href = 'https://unpkg.com/maplibre-gl@4.7.1/dist/maplibre-gl.css'; document.head.appendChild(css);
    var s = document.createElement('script'); s.src = 'https://unpkg.com/maplibre-gl@4.7.1/dist/maplibre-gl.js';
    s.onload = function () { fin(!!window.maplibregl); }; s.onerror = function () { fin(false); };
    document.head.appendChild(s);
    setTimeout(function () { fin(!!window.maplibregl); }, 8000);
  }

  // Label point of a GSA: the point of its largest polygon farthest from any
  // edge (polylabel, Agafonkin 2016). The mean of the vertices sat on the
  // coast where the coastline is finely drawn (GSA 3, 4, 12).
  window.wmLabelPoint = window.wmLabelPoint || function (geom) {
    var polys = geom.type === 'MultiPolygon' ? geom.coordinates : [geom.coordinates], poly = null, bestA = -1;
    polys.forEach(function (p) { var r = p[0], a = 0;
      for (var i = 0, j = r.length - 1; i < r.length; j = i++) a += (r[j][0] + r[i][0]) * (r[j][1] - r[i][1]);
      a = Math.abs(a / 2); if (a > bestA) { bestA = a; poly = p; } });
    var kx = Math.cos(((function () { var y0 = 90, y1 = -90; poly[0].forEach(function (q) { y0 = Math.min(y0, q[1]); y1 = Math.max(y1, q[1]); }); return (y0 + y1) / 2; })()) * Math.PI / 180);
    var P = poly.map(function (r) { return r.map(function (q) { return [q[0] * kx, q[1]]; }); });
    function dist(x, y) {
      var inside = false, d2 = Infinity;
      P.forEach(function (r) { for (var i = 0, j = r.length - 1; i < r.length; j = i++) {
        var a = r[i], b = r[j];
        if ((a[1] > y) !== (b[1] > y) && x < (b[0] - a[0]) * (y - a[1]) / (b[1] - a[1]) + a[0]) inside = !inside;
        var dx = b[0] - a[0], dy = b[1] - a[1], t = (dx || dy) ? ((x - a[0]) * dx + (y - a[1]) * dy) / (dx * dx + dy * dy) : 0;
        t = Math.max(0, Math.min(1, t)); var ex = a[0] + t * dx - x, ey = a[1] + t * dy - y; d2 = Math.min(d2, ex * ex + ey * ey); } });
      return (inside ? 1 : -1) * Math.sqrt(d2);
    }
    function cell(x, y, h) { var d = dist(x, y); return { x: x, y: y, h: h, d: d, max: d + h * Math.SQRT2 }; }
    var x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
    P[0].forEach(function (q) { x0 = Math.min(x0, q[0]); y0 = Math.min(y0, q[1]); x1 = Math.max(x1, q[0]); y1 = Math.max(y1, q[1]); });
    var size = Math.min(x1 - x0, y1 - y0), h = size / 2, cells = [];
    if (!(size > 0)) return [x0 / kx, y0];
    for (var x = x0; x < x1; x += size) for (var y = y0; y < y1; y += size) cells.push(cell(x + h, y + h, h));
    var best = cell((x0 + x1) / 2, (y0 + y1) / 2, 0);
    while (cells.length) {
      cells.sort(function (a, b) { return a.max - b.max; });
      var c = cells.pop();
      if (c.d > best.d) best = c;
      if (c.max - best.d <= 0.01) continue;
      h = c.h / 2;
      cells.push(cell(c.x - h, c.y - h, h), cell(c.x + h, c.y - h, h), cell(c.x - h, c.y + h, h), cell(c.x + h, c.y + h, h));
    }
    return [best.x / kx, best.y];
  };
  function initGL() {
    var data = null;
    try { data = JSON.parse(document.getElementById('wm-gsa-geojson').textContent); } catch (e) {}
    if (!data || !window.maplibregl) return false;
    try { var cv = document.createElement('canvas'); if (!(cv.getContext('webgl2') || cv.getContext('webgl'))) return false; } catch (e) { return false; }
    // bounds of the GSAs
    var bx = [180, 90, -180, -90];
    data.features.forEach(function (f) {
      (f.geometry.type === 'MultiPolygon' ? f.geometry.coordinates : [f.geometry.coordinates]).forEach(function (p) {
        p[0].forEach(function (q) { bx[0] = Math.min(bx[0], q[0]); bx[1] = Math.min(bx[1], q[1]); bx[2] = Math.max(bx[2], q[0]); bx[3] = Math.max(bx[3], q[1]); });
      });
    });
    var BOUNDS = [[bx[0], bx[1]], [bx[2], bx[3]]];
    // a sample of the GSA outline points, to fit the tilted view on the GSAs themselves
    var OUTLINE = [];
    data.features.forEach(function (f) {
      (f.geometry.type === 'MultiPolygon' ? f.geometry.coordinates : [f.geometry.coordinates]).forEach(function (p) {
        var r = p[0], step = Math.max(1, Math.floor(r.length / 60));
        for (var i = 0; i < r.length; i += step) OUTLINE.push(r[i]);
      });
    });
    var PITCH = 12, EXAG = 10, is3d = true;
    var ESRI = 'https://server.arcgisonline.com/ArcGIS/rest/services/Ocean/World_Ocean_Base/MapServer/tile/{z}/{y}/{x}';
    var map;
    try {
      map = new maplibregl.Map({
        container: 'wm-map',
        style: {
          version: 8,
          sources: {
            bathy: { type: 'raster', tileSize: 256, maxzoom: 12,
                     tiles: ['https://tiles.emodnet-bathymetry.eu/2020/baselayer/web_mercator/{z}/{x}/{y}.png'],
                     attribution: 'Bathymetry &copy; <a href="https://emodnet.ec.europa.eu/en/bathymetry" target="_blank">EMODnet</a>' },
            dem: { type: 'raster-dem', encoding: 'terrarium', tileSize: 256, maxzoom: 11,
                   tiles: ['https://s3.amazonaws.com/elevation-tiles-prod/terrarium/{z}/{x}/{y}.png'],
                   attribution: 'Relief: <a href="https://registry.opendata.aws/terrain-tiles/" target="_blank">AWS Terrain Tiles</a>' },
            gsa: { type: 'geojson', data: data },
            custom: { type: 'geojson', data: { type: 'FeatureCollection', features: [] } }
          },
          layers: [
            { id: 'bg', type: 'background', paint: { 'background-color': '#cfe3ef' } },
            { id: 'bathy', type: 'raster', source: 'bathy' },
            { id: 'shade', type: 'hillshade', source: 'dem',
              paint: { 'hillshade-exaggeration': 0.45, 'hillshade-shadow-color': '#0b2a3d', 'hillshade-highlight-color': '#ffffff' } },
            { id: 'gsa-fill', type: 'fill', source: 'gsa', paint: { 'fill-color': '#d5dde3', 'fill-opacity': 0.15 } },
            { id: 'gsa-line', type: 'line', source: 'gsa', paint: { 'line-color': '#8a99a6', 'line-width': 1 } },
            { id: 'gsa-hover', type: 'line', source: 'gsa', filter: ['==', ['get', 'gsa_num'], -1], paint: { 'line-color': '#0b4f6c', 'line-width': 3 } },
            { id: 'custom-fill', type: 'fill', source: 'custom', paint: { 'fill-color': '#d9480f', 'fill-opacity': 0.18 } },
            { id: 'custom-line', type: 'line', source: 'custom', paint: { 'line-color': '#d9480f', 'line-width': 2 } }
          ]
        },
        bounds: BOUNDS, fitBoundsOptions: { padding: 12 }, maxPitch: 70,
        scrollZoom: false, attributionControl: { compact: true }
      });
    } catch (e) { return false; }
    map.addControl(new maplibregl.NavigationControl({ visualizePitch: true }), 'top-left');
    // 2D / 3D switch
    var ctl = { onAdd: function () {
      var d = document.createElement('div'); d.className = 'maplibregl-ctrl maplibregl-ctrl-group';
      var b = document.createElement('button'); b.type = 'button'; b.title = 'Flat map / 3D relief';
      b.style.cssText = 'width:auto;padding:0 8px;font:600 12px system-ui,sans-serif'; b.textContent = '2D';
      b.onclick = function () { is3d = !is3d; b.textContent = is3d ? '2D' : '3D'; view(true); };
      d.appendChild(b); return d; }, onRemove: function () {} };
    map.addControl(ctl, 'top-left');
    // EMODnet tiles not reachable: Esri ocean basemap instead
    var bErr = 0;
    map.on('error', function (e) {
      if (e && e.sourceId === 'bathy' && ++bErr === 3 && map.getSource('bathy').setTiles) map.getSource('bathy').setTiles([ESRI]);
    });
    // Fit the GSAs in the tilted view: a flat fit leaves the near (south)
    // edge too narrow, so the camera is re-centred on the projected GSA
    // outline and zoomed out until all of it is on screen
    function view(animate) {
      if (is3d) map.setTerrain({ source: 'dem', exaggeration: EXAG }); else map.setTerrain(null);
      var start = { center: map.getCenter(), zoom: map.getZoom(), pitch: map.getPitch(), bearing: map.getBearing() };
      var cam = map.cameraForBounds(BOUNDS, { padding: 10 });
      if (!cam) return;
      var c = map.getCanvas(), w = c.clientWidth, h = c.clientHeight, pad = 10;
      var corners = OUTLINE;
      var t = { center: cam.center, zoom: cam.zoom + 0.4, pitch: is3d ? PITCH : 0, bearing: 0 };
      for (var i = 0; i < 40; i++) {
        map.jumpTo(t);
        var px = corners.map(function (q) { return map.project(q); });
        var x0 = Math.min.apply(null, px.map(function (q) { return q.x; })), x1 = Math.max.apply(null, px.map(function (q) { return q.x; }));
        var y0 = Math.min.apply(null, px.map(function (q) { return q.y; })), y1 = Math.max.apply(null, px.map(function (q) { return q.y; }));
        var ctr = map.unproject([(x0 + x1) / 2, (y0 + y1) / 2]);
        t.center = [ctr.lng, ctr.lat];
        if (x0 >= pad && x1 <= w - pad && y0 >= pad && y1 <= h - pad && i > 0) break;
        t.zoom -= 0.08;
      }
      map.jumpTo(t);
      if (animate) { map.jumpTo(start); map.easeTo(Object.assign({ duration: 1200 }, t)); }
    }
    function isCustom() { return $('input[name="area_mode"]:checked').val() === 'custom'; }
    function paint() {
      if (!map.getLayer('gsa-fill')) return;
      var sel = ['in', ['get', 'gsa_num'], ['literal', checked()]];
      var uns = ['in', ['get', 'gsa_num'], ['literal', UNSURVEYED]];
      if (isCustom()) {
        map.setPaintProperty('gsa-fill', 'fill-color', '#d5dde3'); map.setPaintProperty('gsa-fill', 'fill-opacity', 0.05);
        map.setPaintProperty('gsa-line', 'line-color', '#b8c4cc'); map.setPaintProperty('gsa-line', 'line-width', 1);
      } else {
        map.setPaintProperty('gsa-fill', 'fill-color', ['case', sel, ['case', uns, '#f0a202', '#1b7f9e'], '#d5dde3']);
        map.setPaintProperty('gsa-fill', 'fill-opacity', ['case', sel, 0.5, 0.15]);
        map.setPaintProperty('gsa-line', 'line-color', ['case', sel, '#0b4f6c', '#8a99a6']);
        map.setPaintProperty('gsa-line', 'line-width', ['case', sel, 1.5, 1]);
      }
    }
    var shapeData = null;
    function drawBox() {
      paint();
      var src = map.getSource('custom'); if (!src) return;
      var empty = { type: 'FeatureCollection', features: [] };
      if (!isCustom()) { src.setData(empty); return; }
      if ($('input[name="custom_type"]:checked').val() === 'shapefile') {
        src.setData(shapeData || empty);
        if (shapeData) {
          var b = [180, 90, -180, -90];
          JSON.stringify(shapeData.features ? shapeData : { features: [shapeData] }).replace(/\[\s*(-?[\d.]+)\s*,\s*(-?[\d.]+)\s*\]/g, function (m, x, y) {
            x = +x; y = +y; b[0] = Math.min(b[0], x); b[1] = Math.min(b[1], y); b[2] = Math.max(b[2], x); b[3] = Math.max(b[3], y); return m; });
          if (b[0] < b[2]) map.fitBounds([[b[0], b[1]], [b[2], b[3]]], { padding: 30, maxZoom: 9, pitch: map.getPitch() });
        }
        return;
      }
      var v = ['bbox_xmin', 'bbox_xmax', 'bbox_ymin', 'bbox_ymax'].map(function (id) { return parseFloat($('#' + id).val()); });
      if (v.every(function (x) { return !isNaN(x); }) && v[1] > v[0] && v[3] > v[2])
        src.setData({ type: 'Feature', properties: {}, geometry: { type: 'Polygon',
          coordinates: [[[v[0], v[2]], [v[1], v[2]], [v[1], v[3]], [v[0], v[3]], [v[0], v[2]]]] } });
      else src.setData(empty);
    }
    map.on('load', function () {
      view(false);
      // GSA numbers, at the point of each GSA's largest polygon farthest from its edges
      var seen = {};
      data.features.forEach(function (f) {
        var n = f.properties.gsa_num; if (n == null || seen[n]) return;
        var best = window.wmLabelPoint(f.geometry);
        seen[n] = true;
        var lab = document.createElement('div'); lab.className = 'wm-gl-gsa'; lab.textContent = n;
        new maplibregl.Marker({ element: lab }).setLngLat(best).addTo(map);
      });
      paint(); drawBox();
    });
    var pop = new maplibregl.Popup({ closeButton: false, closeOnClick: false, offset: 8, className: 'wm-gl-tip' });
    map.on('mousemove', 'gsa-fill', function (e) {
      var f = e.features && e.features[0]; if (!f) return;
      var g = f.properties.gsa_num; map.getCanvas().style.cursor = isCustom() ? '' : 'pointer';
      if (!isCustom()) map.setFilter('gsa-hover', ['==', ['get', 'gsa_num'], g]);
      pop.setLngLat(e.lngLat).setHTML('<b>GSA ' + g + ' - ' + f.properties.SMU_NAME + (UNSURVEYED.indexOf(g) !== -1 ? ' (no MEDITS)' : '') + '</b>').addTo(map);
    });
    map.on('mouseleave', 'gsa-fill', function () { map.getCanvas().style.cursor = ''; map.setFilter('gsa-hover', ['==', ['get', 'gsa_num'], -1]); pop.remove(); });
    map.on('click', 'gsa-fill', function (e) {
      if ($('input[name="area_mode"]:checked').val() !== 'westmed') return;
      var f = e.features && e.features[0]; if (!f) return;
      var g = f.properties.gsa_num, s = checked(), i = s.indexOf(g);
      if (i === -1) s.push(g); else s.splice(i, 1);
      setGsas(s);
    });
    // legend
    var lg = document.createElement('div'); lg.className = 'wm-legend wm-gl-legend';
    lg.innerHTML = '<i style="background:#1b7f9e"></i>In the model, MEDITS survey<br>' +
                   '<i style="background:#f0a202"></i>In the model, no survey (GSA 3, 4, 12)<br>' +
                   '<i style="background:#d5dde3"></i>Not in the model';
    document.getElementById('wm-map').appendChild(lg);
    $(document).on('change', 'input[name="gsas"]', paint);
    $(document).on('change', 'input[name="area_mode"], input[name="custom_type"]', drawBox);
    if (window.Shiny && Shiny.addCustomMessageHandler)
      Shiny.addCustomMessageHandler('wm-custom-shape', function (m) { shapeData = m.geojson ? JSON.parse(m.geojson) : null; drawBox(); });
    $(document).on('input change', '#bbox_xmin, #bbox_xmax, #bbox_ymin, #bbox_ymax', drawBox);
    bindCommon();
    // the card may be laid out after the map: follow the size of the box
    if (window.ResizeObserver) new ResizeObserver(function () { map.resize(); }).observe(document.getElementById('wm-map'));
    setTimeout(function () { map.resize(); view(false); }, 400);
    return true;
  }
  // quick GSA buttons and the Copy button (both maps)
  function bindCommon() {
    $(document).on('click', '.wm-quick .btn', function () {
      var s = String($(this).data('gsas'));
      setGsas(s ? s.split(',').map(Number) : []);
    });
    $(document).on('click', '#wm-copy', function () {
      var btn = this;
      navigator.clipboard.writeText($('#config_text').text()).then(function () {
        btn.textContent = 'Copied!'; setTimeout(function () { btn.textContent = 'Copy'; }, 1200);
      });
    });
  }
  var glTried = false;
  function init() {
    if (!document.getElementById('wm-map')) return setTimeout(init, 200);
    if (!glTried) {
      glTried = true;
      if (window.maplibregl) { if (initGL()) return; }
      else return loadGL(function (ok) { if (!(ok && initGL())) initLeaflet(); });
    }
    initLeaflet();
  }
  var tries = 0;
  function initLeaflet() {
    if (typeof L === 'undefined' || !document.getElementById('wm-map')) {
      if (++tries === 50 && document.getElementById('wm-map'))   // 10 s without Leaflet: say so instead of a blank box
        document.getElementById('wm-map').innerHTML = '<div style="padding:1rem;color:#8a4b00">The map library (Leaflet) did not load: WMed-EwEbuilder/leaflet/leaflet.js is missing and the CDN could not be reached. Use the GSA checkboxes instead.</div>';
      return setTimeout(initLeaflet, 200);
    }
    var map = L.map('wm-map', { scrollWheelZoom: false, zoomSnap: 0.25 });
    // Esri Ocean basemap (no API key); falls back to OpenStreetMap if its tiles fail
    var base = L.tileLayer('https://server.arcgisonline.com/ArcGIS/rest/services/Ocean/World_Ocean_Base/MapServer/tile/{z}/{y}/{x}', {
      attribution: 'Tiles &copy; Esri - GEBCO, NOAA, Garmin', maxZoom: 10 }).addTo(map);
    var fails = 0;
    base.on('tileerror', function () {
      if (++fails === 3) {
        map.removeLayer(base);
        L.tileLayer('https://tile.openstreetmap.org/{z}/{x}/{y}.png', {
          attribution: '&copy; OpenStreetMap contributors', maxZoom: 10 }).addTo(map);
      }
    });
    var data = null;
    try { data = JSON.parse(document.getElementById('wm-gsa-geojson').textContent); } catch (e) {}
    var layer = null, rect = null;
    var CUSTOM_BG = { fillOpacity: 0.05, color: '#b8c4cc', weight: 1, fillColor: '#d5dde3' };
    function isCustom() { return $('input[name="area_mode"]:checked').val() === 'custom'; }
    function style(f) {
      var g = f.properties.gsa_num, on = checked().indexOf(g) !== -1, uns = UNSURVEYED.indexOf(g) !== -1;
      return { color: on ? '#0b4f6c' : '#8a99a6', weight: on ? 1.5 : 1,
               fillColor: on ? (uns ? '#f0a202' : '#1b7f9e') : '#d5dde3', fillOpacity: on ? 0.5 : 0.15 };
    }
    if (data) {
      layer = L.geoJSON(data, {
        style: style,
        onEachFeature: function (f, l) {
          var g = f.properties.gsa_num;
          l.bindTooltip('GSA ' + g + ' - ' + f.properties.SMU_NAME +
                        (UNSURVEYED.indexOf(g) !== -1 ? ' (no MEDITS)' : ''), { sticky: true });
          l.on('click', function () {
            if ($('input[name="area_mode"]:checked').val() !== 'westmed') return;
            var s = checked(), i = s.indexOf(g);
            if (i === -1) s.push(g); else s.splice(i, 1);
            setGsas(s);
          });
          // Custom region: GSAs are only a faint background - hovering must not
          // repaint them in the GSA-selection colours (resetStyle used the
          // selection style, so hovered GSAs looked selected)
          l.on('mouseover', function () { if (!isCustom()) l.setStyle({ weight: 3 }); });
          l.on('mouseout', function () { l.setStyle(isCustom() ? CUSTOM_BG : style(f)); });
        }
      }).addTo(map);
      map.fitBounds(layer.getBounds(), { padding: [10, 10] });
      var legend = L.control({ position: 'topright' });
      legend.onAdd = function () {
        var d = L.DomUtil.create('div', 'wm-legend');
        d.innerHTML = '<i style="background:#1b7f9e"></i>In the model, MEDITS survey<br>' +
                      '<i style="background:#f0a202"></i>In the model, no survey (GSA 3, 4, 12)<br>' +
                      '<i style="background:#d5dde3"></i>Not in the model';
        return d;
      };
      legend.addTo(map);
    } else { map.setView([39, 5], 5); }
    var shapeLayer = null, shapeData = null;
    function drawBox() {
      if (rect) { map.removeLayer(rect); rect = null; }
      if (shapeLayer) { map.removeLayer(shapeLayer); shapeLayer = null; }
      var custom = $('input[name="area_mode"]:checked').val() === 'custom';
      if (layer) layer.setStyle(custom ? CUSTOM_BG : style);
      if (!custom) { if (layer) layer.setStyle(style); return; }
      if ($('input[name="custom_type"]:checked').val() === 'shapefile') {
        if (shapeData) {
          shapeLayer = L.geoJSON(shapeData, { style: { color: '#d9480f', weight: 2, fillOpacity: 0.25 } }).addTo(map);
          map.fitBounds(shapeLayer.getBounds(), { padding: [20, 20], maxZoom: 9 });
        }
        return;
      }
      var v = ['bbox_xmin', 'bbox_xmax', 'bbox_ymin', 'bbox_ymax'].map(function (id) { return parseFloat($('#' + id).val()); });
      if (v.every(function (x) { return !isNaN(x); }) && v[1] > v[0] && v[3] > v[2]) {
        rect = L.rectangle([[v[2], v[0]], [v[3], v[1]]], { color: '#d9480f', weight: 2, fillOpacity: 0.15 }).addTo(map);
      }
    }
    $(document).on('change', 'input[name="gsas"]', function () { if (layer && !isCustom()) layer.setStyle(style); });
    $(document).on('change', 'input[name="area_mode"], input[name="custom_type"]', drawBox);
    function onShape(m) { shapeData = m.geojson ? JSON.parse(m.geojson) : null; drawBox(); }
    if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler('wm-custom-shape', onShape);
    $(document).on('input change', '#bbox_xmin, #bbox_xmax, #bbox_ymin, #bbox_ymax', drawBox);
    bindCommon();
    setTimeout(function () { map.invalidateSize(); if (layer) map.fitBounds(layer.getBounds(), { padding: [10, 10] }); }, 400);
  }
  $(init);

  // --- Zoomable plot viewer: click a plot, wheel or +/- to zoom, drag to move, Esc to close
  var lb, img, sc = 1, tx = 0, ty = 0, drag = null, seq = [], pos = 0;
  // Left/right arrows (or the < > buttons) go to the previous/next plot of
  // the same set: the visible thumbnails of All plots, the Key plots, or the
  // figures in the text.
  function showAt(i) {
    if (!seq.length) return;
    pos = (i + seq.length) % seq.length;
    var el = seq[pos];
    img.onload = fit; img.src = el.currentSrc || el.src;
    lb.find('.wm-lb-name').text(($(el).attr('alt') || '') + (seq.length > 1 ? '   (' + (pos + 1) + ' / ' + seq.length + ')' : ''));
    lb.find('[data-z="prev"], [data-z="next"]').toggle(seq.length > 1);
    lb.show(); if (img.complete) fit();
  }
  function apply() { img.style.transform = 'translate(' + tx + 'px,' + ty + 'px) scale(' + sc + ')'; }
  function fit() {
    var w = img.naturalWidth, h = img.naturalHeight, W = window.innerWidth, H = window.innerHeight;
    sc = Math.min(W / w, (H - 60) / h, 1); tx = (W - w * sc) / 2; ty = (H - h * sc) / 2 + 20; apply();
  }
  function zoomAt(f, cx, cy) {
    var ns = Math.min(Math.max(sc * f, 0.1), 8);
    tx = cx - (cx - tx) * ns / sc; ty = cy - (cy - ty) * ns / sc; sc = ns; apply();
  }
  function build() {
    lb = $('<div id="wm-lightbox"><div class="wm-lb-bar">' +
           '<button data-z="prev" title="Previous (left arrow)">&lsaquo;</button><button data-z="next" title="Next (right arrow)">&rsaquo;</button>' +
           '<button data-z="in">+</button><button data-z="out">&minus;</button>' +
           '<button data-z="fit">Fit</button><button data-z="full">100%</button><button data-z="close">Close &times;</button></div>' +
           '<div class="wm-lb-name"></div>' +
           '<img alt=""><div class="wm-lb-hint">Left/right arrows: previous/next plot - mouse wheel or +/- to zoom - drag to move - Esc to close</div></div>').appendTo('body');
    img = lb.find('img')[0];
    lb.on('click', 'button', function () {
      var z = $(this).data('z'), W = window.innerWidth / 2, H = window.innerHeight / 2;
      if (z === 'in') zoomAt(1.4, W, H); else if (z === 'out') zoomAt(1 / 1.4, W, H);
      else if (z === 'fit') fit(); else if (z === 'full') zoomAt(1 / sc, W, H);
      else if (z === 'prev') showAt(pos - 1); else if (z === 'next') showAt(pos + 1); else lb.hide();
    });
    lb[0].addEventListener('wheel', function (e) { e.preventDefault(); zoomAt(e.deltaY < 0 ? 1.15 : 1 / 1.15, e.clientX, e.clientY); }, { passive: false });
    $(img).on('mousedown', function (e) { e.preventDefault(); drag = { x: e.clientX - tx, y: e.clientY - ty }; img.style.cursor = 'grabbing'; });
    $(document).on('mousemove', function (e) { if (drag) { tx = e.clientX - drag.x; ty = e.clientY - drag.y; apply(); } });
    $(document).on('mouseup', function () { drag = null; if (img) img.style.cursor = 'grab'; });
    $(document).on('keydown', function (e) {
      if (!lb || !lb.is(':visible')) return;
      if (e.key === 'Escape') lb.hide();
      else if (e.key === 'ArrowRight') { e.preventDefault(); showAt(pos + 1); }
      else if (e.key === 'ArrowLeft') { e.preventDefault(); showAt(pos - 1); }
    });
  }
  function wmFilter() {
    var f = $('.wm-filter .btn.active').data('folder') || '', q = ($('#wm-search').val() || '').toLowerCase();
    $('.wm-thumb').each(function () {
      var ok = (!f || $(this).data('folder') === f) && (!q || String($(this).data('name')).indexOf(q) !== -1);
      $(this).toggle(ok);
    });
  }
  $(document).on('click', '.wm-filter .btn', function () {
    $('.wm-filter .btn').removeClass('active'); $(this).addClass('active'); wmFilter();
  });
  $(document).on('input', '#wm-search', wmFilter);
  // Figures in the text: their image comes from out_dir through the Shiny session
  function wmFillFiles(m) {
    $('img[data-wmrepo]').each(function () {
      var el = this;
      el.onerror = function () {
        $(el).replaceWith($('<div class="alert alert-secondary small"></div>').text('Image not found in the repo: ' + $(el).data('wmrepo')));
      };
      el.src = m.repo + '&f=' + encodeURIComponent($(el).data('wmrepo')) + '&v=' + m.v; el.style.cursor = 'zoom-in';
    });
    $('[data-wmfile]').each(function () {
      var el = this, url = m.base + '&f=' + encodeURIComponent($(el).data('wmfile')) + '&v=' + m.v;
      if (el.tagName === 'IMG') {
        el.onerror = function () {
          $(el).replaceWith($('<div class="alert alert-secondary small"></div>').text(
            'Figure not yet available (' + $(el).data('wmfile') + '): run ' + ($(el).data('wmhint') || 'the pipeline') + ' first.'));
        };
        el.src = url; el.style.cursor = 'zoom-in';
      } else { el.href = url; }
    });
  }
  if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler('wmfile-base', wmFillFiles);
  else $(document).on('shiny:connected', function () { Shiny.addCustomMessageHandler('wmfile-base', wmFillFiles); });
  $(document).on('click', 'img[data-wmfile], img[data-wmrepo]', function () {
    if (!this.naturalWidth || this.naturalWidth < 2) return;
    if (!lb) build();
    seq = $('img[data-wmfile], img[data-wmrepo]').filter(function () { return this.naturalWidth > 1; }).toArray();
    showAt(Math.max(seq.indexOf(this), 0));
  });
  $(document).on('click', '.wm-results img', function () {
    if (!this.src || this.naturalWidth === 0) return;
    if (!lb) build();
    var grid = $(this).closest('.wm-grid');
    seq = (grid.length ? grid.find('.wm-thumb:visible img') : $(this).closest('.tab-pane').find('img.wm-key-img')).toArray();
    if (seq.indexOf(this) < 0) seq = [this];
    showAt(seq.indexOf(this));
  });
})();
)---"))
)
