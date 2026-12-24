## EwE tool suite - EwERunner. This file: EwERunner/app.R
## =================================================================
## EwERunner - Ecosim and Ecospace runs in time and space
## Created by: Daniel Vilas
##
## Runs Ecosim (time) and Ecospace (space and time) models under different parameter
## configurations with the EwE automation runner in Docker, and shows and
## compares the simulations. Building the model
## inputs is the job of the WMed-EwEbuilder page; this app only runs models.
##
##   1 Model     Docker and the runner image; the model folder (.eiixml,
##               driver files, maps); what the model has
##   2 Scenario  scenarios, years, fleet effort, closures (MPAs), driver
##               file, and WMed-EwEbuilder inputs: 05b driver maps in place
##               of a driver dataset of the model, 05c AquaMaps response
##               functions in place of the model's response functions
##   3 Run       start a run (in the background), its log, all runs
##   4 Results   time series (Ecosim; Ecospace mean over the cells) and maps
##   5 Compare   two runs: time series together, maps and their difference
##
## Start it from R in the repository folder:  shiny::runApp("EwERunner")
## Needs Docker Desktop running (on an Apple-silicon Mac with Rosetta on:
## Settings > General > "Use Rosetta for x86_64/amd64 emulation").
## Runs are kept in <out_dir>/ewe_runs/, the example model in <out_dir>/ewe_models/.
## =================================================================

suppressPackageStartupMessages({ library(shiny); library(data.table); library(ggplot2) })
.app_dir <- getwd()
## the repository: the first folder up from here that holds WMed-EwEbuilder/lib_ewe_runner.R
.repo <- local({ d <- normalizePath(.app_dir); for (i in 1:5) { if (file.exists(file.path(d, "WMed-EwEbuilder", "lib_ewe_runner.R"))) break; d <- dirname(d) }; d })
source(file.path(.repo, "WMed-EwEbuilder", "lib_ewe_runner.R"))
source(file.path(.repo, "shared", "suite_style.R"))          # the look of the EwE tool suite
source(file.path(.repo, "shared", "figure_style.R"))         # wm_theme(): the shared figure style
renderPlot <- wm_render_plot   # every plot on the page in the shared style (shared/figure_style.R)
out_dir <- tryCatch({ source(file.path(.repo, "WMed-EwEbuilder", "wmed_paths.R")); wmed_set_paths(git_dir = .repo, quiet = TRUE); get("out_dir", envir = .GlobalEnv) },
                    error = function(e) NA_character_)
if (is.null(out_dir) || is.na(out_dir)) out_dir <- path.expand("~/WMed_EwE_output")
RUNS_DIR <- file.path(out_dir, "ewe_runs"); MODELS_DIR <- file.path(out_dir, "ewe_models")
dir.create(RUNS_DIR, recursive = TRUE, showWarnings = FALSE)

.card <- function(title, ..., step = NULL, icon = NULL) suite_card(title, ..., step = step, icon = icon)
.help <- function(...) tags$div(class = "text-muted small mb-2", ...)
VAR_LAB <- c(temp_surf = "Sea surface temperature", temp_bot = "Bottom temperature", sal_surf = "Surface salinity",
             npp = "Net primary production", phyto_c = "Phytoplankton carbon", phyto_large = "Large phytoplankton", phyto_small = "Small phytoplankton")

## dark navbar: navbar_options() in bslib >= 0.9, bg/inverse before
.nav_style <- if (exists("navbar_options", asNamespace("bslib"))) list(navbar_options = bslib::navbar_options(bg = SUITE_PALETTE$ewerunner[["dark"]], theme = "dark")) else
  list(bg = SUITE_PALETTE$ewerunner[["dark"]], inverse = TRUE)
ui <- do.call(bslib::page_navbar, c(.nav_style, list(
  title = suite_brand("ewerunner"), window_title = "EwERunner", id = "nav", fillable = FALSE,
  theme = suite_theme("ewerunner"),
  header = tagList(suite_page_parts("ewerunner", .repo, "Ecosim and Ecospace runs in time and space under different parameter configurations"),
                   tags$style(HTML(".shiny-notification{position:fixed;top:70px;right:16px} pre{max-height:420px;overflow:auto;font-size:.75rem;border-radius:8px;background:#f6f8fa;padding:.6rem}
                            .table{font-size:.82rem} .ewer-status{font-weight:600}
                            .dm-guide{background:#f2f3fb;border:1px solid #d3d6ef;border-radius:8px;padding:10px 14px;margin:8px 0 12px}
                            .dm-steps{display:flex;flex-wrap:wrap;gap:6px;margin-bottom:8px}
                            .dm-step{padding:3px 10px;border-radius:14px;font-size:13px;background:#e9ecef;color:#555}
                            .dm-step.done{background:#dfe3f7;color:#2f3a8f} .dm-step.now{background:#3f4aa8;color:#fff;font-weight:600}
                            .dm-next{font-size:15px}")), uiOutput("guide")),
  bslib::nav_panel(suite_tab("1", "Model"), value = "1 Model",
    bslib::layout_columns(col_widths = c(5, 7),
      .card("Docker and the EwE runner", step = "1", icon = "\U0001f433",
        .help("The EwE automation runner (Eii.Ecopath.Runner) runs in Docker. Start Docker Desktop first. ",
              "On an Apple-silicon Mac turn on Rosetta in Docker Desktop (Settings > General)."),
        uiOutput("docker_status"),
        actionButton("check", "Check Docker", class = "btn-sm btn-outline-primary"),
        actionButton("pull", "Download the runner image", class = "btn-sm btn-outline-secondary")),
      .card("Model", step = "1", icon = "\U0001f41f",
        .help("A folder with the EwE model as .eiixml (in EwE: save the model as XML) and the files it uses: driver files (.xml), maps (.asc), vulnerability files."),
        textInput("model_dir", "Model folder", value = "", width = "100%", placeholder = "/path/to/model folder"),
        actionButton("load", "Load model", class = "btn-primary btn-sm"),
        actionButton("example", "Use the example model (Anchovy Bay)", class = "btn-sm btn-outline-secondary"),
        tags$hr(), uiOutput("model_summary"))),
    .card("What the model has", step = "1", icon = "\U0001f9e9", uiOutput("model_tables"))),
  bslib::nav_panel(suite_tab("2", "Scenario"), value = "2 Scenario",
    bslib::layout_columns(col_widths = c(4, 4, 4),
      .card("Scenario and years", step = "2", icon = "\U0001f4c5",
        textInput("label", "Run name", value = "", placeholder = "e.g. base, closure 2025"),
        selectInput("ecosim", "Ecosim scenario", choices = NULL),
        selectInput("timeseries", "Ecosim time series", choices = NULL),
        selectInput("ecospace", "Ecospace scenario", choices = NULL),
        numericInput("years", "Years to run", 50, min = 1, max = 300),
        numericInput("spinup", "Ecospace spin-up years", 10, min = 0, max = 100),
        numericInput("save_first", "Save Ecospace maps from year", 2000, min = 1800, max = 2300),
        checkboxInput("ibm", "Ecospace: individual-based stanzas (IBM)", TRUE),
        selectInput("drivers_file", "Driver file (spatial-temporal data)", choices = NULL)),
      .card("Fishing and closures", step = "2", icon = "\U0001f3a3",
        .help("Effort of each fleet relative to the model (1 = as in the model), the whole run."),
        uiOutput("effort_ui"), tags$hr(),
        .help("Closures (MPAs) of the Ecospace scenario."),
        uiOutput("mpa_ui")),
      .card("WMed-EwEbuilder inputs", step = "2", icon = "\U0001f321\ufe0f",
        textInput("builder_out", "WMed-EwEbuilder output folder", value = out_dir, width = "100%"),
        selectInput("env_scen", "Environment scenario (05b / 05s)", choices = NULL),
        tags$b("Driver maps (05b)"),
        .help("A dataset of the driver file can take the 05b monthly maps instead of its own. The 05b maps must be on the model's base map grid."),
        uiOutput("drv_map_ui"), tags$hr(),
        tags$b("Response functions (05c)"),
        .help("A response function of the model can take the AquaMaps envelope of an FG (trapezoid Min, PrefMin, PrefMax, Max) from 05c."),
        uiOutput("resp_ui"))),
    .card("Batch: several scenarios from combinations of values", step = "2", icon = "\U0001f501",
      .help("Give several values to compare (fleet effort: numbers separated by commas; closures: tick the options). ",
            "Every combination is one run; settings left empty keep the single value chosen above. ",
            "The runs of a batch are compared together in the Batch tab."),
      bslib::layout_columns(col_widths = c(3, 3, 3, 3),
        tags$div(tags$b("Fleet effort (x the model)"), uiOutput("b_effort_ui")),
        tags$div(tags$b("Closures (MPAs)"), uiOutput("b_mpa_ui")),
        tags$div(tags$b("Driver map changes"), .help("Values of the change chosen above (Add or Multiply by) for each dataset, e.g. 0, 1, 2"), uiOutput("b_drv_ui")),
        tags$div(tags$b("WMed-EwEbuilder inputs"),
          checkboxInput("b_drv", "With and without the 05b driver maps chosen above", FALSE),
          checkboxInput("b_resp", "With and without the 05c response functions chosen above", FALSE),
          textInput("b_years", "Years to run (several, e.g. 30, 50)", ""),
          numericInput("b_par", "Runs at the same time", 2, min = 1, max = 6))),
      uiOutput("b_count"), tableOutput("b_table"),
      actionButton("run_batch", "Run all combinations", class = "btn-primary")),
    .card("Run-info that will be sent to the runner (single run)", step = "2", icon = "\U0001f9fe", verbatimTextOutput("runinfo_preview"))),
  bslib::nav_panel(suite_tab("3", "Run"), value = "3 Run",
    bslib::layout_columns(col_widths = c(4, 8),
      .card("Run", step = "3", icon = "\u25b6\ufe0f",
        actionButton("run", "Run", class = "btn-primary btn-lg", width = "100%"),
        tags$div(class = "mt-2", uiOutput("run_state")),
        .help("A run goes on in the background; the log updates every few seconds.")),
      .card("Log of the run", step = "3", icon = "\U0001f4dc", verbatimTextOutput("run_log"))),
    .card("Runs", step = "3", icon = "\U0001f4cb", tableOutput("runs_table"))),
  bslib::nav_panel(suite_tab("4", "Results"), value = "4 Results",
    bslib::layout_columns(col_widths = c(3, 9),
      .card("Show", step = "4", icon = "\U0001f441\ufe0f",
        selectInput("res_run", "Run", choices = NULL),
        selectizeInput("res_groups", "Groups", choices = NULL, multiple = TRUE),
        radioButtons("res_what", "Time series", c("Biomass", "Catch"), inline = TRUE),
        tags$hr(),
        selectInput("map_what", "Map", c("Biomass", "Catch", "Effort")),
        selectInput("map_name", "Group or fleet", choices = NULL),
        uiOutput("map_year_ui"),
        tags$hr(),
        actionButton("to_diag", "Check this run in DiagnosEwE", class = "btn-sm btn-outline-primary"),
        .help(class = "mt-1", "Fit of the run to the model's own time series (sum of squares, q, MEF per series, as EwE computes them) and, for Ecospace runs, the maps. The series are written from the model file to the run's folder (timeseries_used.csv)."),
        tags$script(HTML("$(function () { Shiny.addCustomMessageHandler('er_open_url', function (u) { window.open(u, '_blank'); }); });"))),
      bslib::navset_card_tab(
        bslib::nav_panel("Time series", plotOutput("res_ts", height = "560px")),
        bslib::nav_panel("Map", plotOutput("res_map", height = "560px")),
        bslib::nav_panel("Inputs used",
          .help("What EwE reports it used in this run (Ecospace RunInfo), and the driver maps the run read."),
          tableOutput("inp_layers"), uiOutput("inp_notes"),
          bslib::layout_columns(col_widths = c(6, 6), selectInput("inp_ds", "Driver dataset of the run", choices = NULL, width = "100%"),
                                uiOutput("inp_date_ui")),
          plotOutput("inp_map", height = "460px"))))),
  bslib::nav_panel(suite_tab("5", "Compare"), value = "5 Compare",
    bslib::layout_columns(col_widths = c(3, 9),
      .card("Runs", step = "5", icon = "\U0001f4cb",
        selectInput("cmp_a", "Run A (reference)", choices = NULL),
        selectInput("cmp_b", "Run B", choices = NULL),
        selectizeInput("cmp_groups", "Groups", choices = NULL, multiple = TRUE),
        radioButtons("cmp_src", "Time series", c("Ecosim biomass" = "sim_b", "Ecosim catch" = "sim_c", "Ecospace mean biomass" = "spc_b"), selected = "sim_b"),
        tags$hr(),
        selectInput("cmp_map_what", "Map", c("Biomass", "Catch", "Effort")),
        selectInput("cmp_map_name", "Group or fleet", choices = NULL),
        uiOutput("cmp_year_ui")),
      bslib::navset_card_tab(
        bslib::nav_panel("Time series", plotOutput("cmp_ts", height = "520px"), tableOutput("cmp_table")),
        bslib::nav_panel("Maps", plotOutput("cmp_map", height = "520px"))))),
  bslib::nav_panel(suite_tab("6", "Batch"), value = "6 Batch",
    bslib::layout_columns(col_widths = c(3, 9),
      .card("Batch", step = "6", icon = "\U0001f501",
        selectInput("bt_batch", "Batch", choices = NULL),
        radioButtons("bt_src", "Values", c("Ecosim biomass" = "sim_b", "Ecosim catch" = "sim_c", "Ecospace mean biomass" = "spc_b"), selected = "sim_b"),
        selectInput("bt_ref", "Reference run", choices = NULL),
        selectInput("bt_group", "Group (time series)", choices = NULL),
        downloadButton("bt_dl", "Download the last-year table (csv)", class = "btn-sm btn-outline-secondary")),
      bslib::navset_card_tab(
        bslib::nav_panel("Time series", plotOutput("bt_ts", height = "560px")),
        bslib::nav_panel("Change vs reference", plotOutput("bt_heat", height = "620px")),
        bslib::nav_panel("Table", tableOutput("bt_table")))))
)))

server <- function(input, output, session) {
  rv <- reactiveValues(model = NULL, status = NULL, running = NULL, runs_tick = 0)

  ## --- 1 Model ----------------------------------------------------------------
  observeEvent(input$check, rv$status <- ewer_status(), ignoreNULL = FALSE)
  observeEvent(input$pull, withProgress(message = "Downloading the runner image (first time: a few minutes)", value = 0.3,
                                        rv$status <- ewer_status(pull = TRUE)))
  output$docker_status <- renderUI({ s <- rv$status; if (is.null(s)) return(NULL)
    tags$p(class = paste("ewer-status", if (isTRUE(s$ok)) "text-success" else "text-danger"), s$message) })
  load_model <- function(d) {
    m <- tryCatch(ewer_model_info(d), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(m)) return()
    rv$model <- m
    updateSelectInput(session, "ecosim", choices = m$ecosim)
    ## "(none)" and not "": the dropdowns drop an option whose value is empty
    updateSelectInput(session, "timeseries", choices = c("None" = "(none)", m$timeseries), selected = m$timeseries[1] %||% "(none)")
    updateSelectInput(session, "ecospace", choices = c("None (Ecosim only)" = "(none)", m$ecospace), selected = m$ecospace[1] %||% "(none)")
    updateSelectInput(session, "drivers_file", choices = c("None" = "(none)", m$driver_files), selected = m$driver_files[1] %||% "(none)")
    showNotification(paste("Model loaded:", m$file, "- now set up the scenario."), type = "message")
    .go_tab("2 Scenario")
  }
  observeEvent(input$load, { req(nzchar(input$model_dir)); load_model(input$model_dir) })
  ## --- guide: where the user is and what to do next (shown on every tab) ---
  .go_tab <- function(tab) bslib::nav_select("nav", tab, session = session)
  guide <- reactive({ rv$runs_tick; s <- rv$status; m <- rv$model
    r <- ewer_runs(RUNS_DIR); ndone <- if (nrow(r)) sum(r$status == "done") else 0L; busy <- length(rv$active) + length(rv$queue)
    done <- c(model = isTRUE(s$ok) && !is.null(m), scenario = !is.null(m) && (busy > 0 || ndone > 0), run = ndone > 0, results = ndone > 0, compare = ndone > 1)
    on_scen <- identical(input$nav, "2 Scenario")
    n <- if (!isTRUE(s$ok)) list(i = 1, tab = "1 Model", txt = paste0(if (!is.null(s$message)) paste0(s$message, " ") else "",
                                     "Open Docker Desktop, wait until it says it is running, then click 'Check Docker' (the first time, also 'Download the runner image')."))
      else if (is.null(m)) list(i = 1, tab = "1 Model", txt = "Load your model: paste the folder that has the .eiixml file in 'Model folder' and click 'Load model'. To try it first, click 'Use the example model (Anchovy Bay)'.")
      else if (busy > 0) list(i = 3, tab = "3 Run", txt = sprintf("Running (%d running, %d waiting). It goes on in the background; the log shows progress. You can keep using the app.", length(rv$active), length(rv$queue)))
      else if (!done[["run"]] && !on_scen) list(i = 2, tab = "2 Scenario", txt = "Set up the scenario: give the run a name, check the years, and change fleet effort or closures if you want (leave the defaults for a first run).")
      else if (!done[["run"]]) list(i = 3, tab = "3 Run", txt = "Scenario ready? Go to Run and click the big Run button.")
      else if (!done[["compare"]]) list(i = 4, tab = "4 Results", txt = "Your run is done: see its time series and maps in Results. To compare, change the scenario (e.g. a closure) and run it again.")
      else list(i = 5, tab = "5 Compare", txt = "Compare two runs side by side in Compare, or test many combinations at once with the Batch box in 2 Scenario.")
    list(done = done, next_step = n) })
  output$guide <- renderUI({ g <- guide(); d <- g$done; n <- g$next_step
    lab <- c("1 Model (Docker and model)", "2 Scenario", "3 Run", "4 Results", "5 Compare")    # the same numbers as the tabs
    st <- vapply(seq_along(lab), function(k) if (k == n$i) "now" else if (d[[k]]) "done" else "", "")
    tags$div(class = "dm-guide",
      tags$div(class = "dm-steps", lapply(seq_along(lab), function(k) tags$span(class = paste("dm-step", st[k]), paste0(if (st[k] == "done") "\u2714 " else "", lab[k])))),
      tags$div(class = "dm-next", tags$b("Next: "), n$txt, " ",
        if (!identical(input$nav, n$tab)) actionButton("guide_go", paste0("Go to ", sub("^[0-9] ", "", n$tab), " \u2192"), class = "btn-sm btn-primary ms-2"))) })
  observeEvent(input$guide_go, .go_tab(guide()$next_step$tab))
  observeEvent(input$example, {
    d <- withProgress(message = "Getting Anchovy Bay from the runner repository", value = 0.4,
                      tryCatch(ewer_example_model(MODELS_DIR), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL }))
    if (is.null(d)) return()
    updateTextInput(session, "model_dir", value = d); load_model(d)
    updateNumericInput(session, "save_first", value = 2000)
  })
  output$model_summary <- renderUI({ m <- rv$model; if (is.null(m)) return(.help("No model loaded."))
    tags$div(tags$b(m$file), tags$br(), sprintf("%d groups, %d fleets; Ecosim: %s; Ecospace: %s; %d driver file(s)",
             nrow(m$groups), nrow(m$fleets), paste(m$ecosim, collapse = ", "), paste(m$ecospace, collapse = ", ") %||% "none", length(m$driver_files))) })
  output$model_tables <- renderUI({ m <- rv$model; if (is.null(m)) return(.help("Load a model (or the example) to see its groups, fleets, maps and drivers here."))
    dd <- if (length(m$driver_files)) ewer_driver_datasets(file.path(m$dir, m$driver_files[1])) else data.table()
    if (nrow(dd) && nrow(m$connections)) dd <- merge(dd, m$connections[, .(guid, layer, connected_as = variable)], by = "guid", all.x = TRUE)
    bslib::layout_columns(col_widths = c(3, 3, 6),
      tags$div(tags$b("Groups"), renderTable(m$groups[, .(group)])), tags$div(tags$b("Fleets"), renderTable(m$fleets[, .(fleet)]),
        tags$b("Closures (MPAs)"), renderTable(data.table(MPA = m$mpas))),
      tags$div(tags$b("Environmental response functions"), renderTable(if (nrow(m$responses)) m$responses[, .(func, x_min, x_max, used_by, driver)] else data.table()),
               tags$b(paste("Datasets of", m$driver_files[1] %||% "(no driver file)")),
               renderTable(if (nrow(dd)) dd[, .(dataset, variable, maps = n_files, first, last, layer = fifelse(is.na(layer), "", layer))] else data.table())))
  })

  ## --- 2 Scenario ---------------------------------------------------------------------
  output$effort_ui <- renderUI({ m <- rv$model; if (is.null(m) || !nrow(m$fleets)) return(.help("No fleets."))
    lapply(seq_len(nrow(m$fleets)), function(i) sliderInput(paste0("eff_", i), m$fleets$fleet[i], min = 0, max = 5, value = 1, step = 0.1, width = "100%")) })
  output$mpa_ui <- renderUI({ m <- rv$model; if (is.null(m) || !length(m$mpas)) return(.help("No closures in the model."))
    ## closure maps: .asc files in the model folder itself or with "mpa" in the name (not the driver maps)
    maps <- list.files(m$dir, "\\.asc$", recursive = TRUE)
    maps <- maps[!grepl("/", maps) | grepl("mpa|closure|closed", maps, ignore.case = TRUE)]
    lapply(seq_along(m$mpas), function(i) tags$div(class = "mb-2", tags$b(m$mpas[i]),
      radioButtons(paste0("mpa_mode_", i), NULL, c("As in the model" = "model", "Open (no closure)" = "open", "Closure map from a date" = "map"), inline = FALSE),
      conditionalPanel(sprintf("input.mpa_mode_%d == 'map'", i),
        selectInput(paste0("mpa_map_", i), "Map (.asc; 1 = closed cell)", choices = maps),
        bslib::layout_columns(col_widths = c(6, 6),
          numericInput(paste0("mpa_year_", i), "From year", 2025, min = 1800, max = 2300, step = 1),
          selectInput(paste0("mpa_month_", i), "month", stats::setNames(1:12, month.abb), selected = 1))))) })
  observe({ s <- ewer_builder_scenarios(input$builder_out %||% "")
    updateSelectInput(session, "env_scen", choices = if (nrow(s)) stats::setNames(s$dir, paste(s$scenario, "-", s$grid)) else c("No 05b maps found" = "")) })
  b_vars <- reactive({ d <- input$env_scen; if (is.null(d) || !nzchar(d) || !file.exists(file.path(d, "ecospace_driver_index.csv"))) return(character(0))
    v <- unique(ewer_builder_index(d)$variable); stats::setNames(v, ifelse(v %in% names(VAR_LAB), paste0(VAR_LAB[v], " (", v, ")"), v)) })
  conn_ds <- reactive({ m <- rv$model; f <- input$drivers_file; if (identical(f, "(none)")) f <- ""
    if (is.null(m) || is.null(f) || !nzchar(f)) return(data.table())
    dd <- ewer_driver_datasets(file.path(m$dir, f))
    if (nrow(m$connections)) dd <- merge(dd, m$connections[, .(guid, layer, connected_as = variable)], by = "guid", all.x = FALSE) else dd <- dd[0]
    dd[variable %in% c("LayerDriver", "LayerBiomassForcing", "LayerBiomassRelativeForcing")] })
  .ds_lab <- function(dd, i) paste0(if (is.na(dd$layer[i])) sub("^Layer", "", dd$connected_as[i]) else dd$layer[i], " - ", dd$dataset[i])
  output$drv_map_ui <- renderUI({ dd <- conn_ds(); v <- b_vars()
    if (!nrow(dd)) return(.help("No dataset of the driver file is connected to a layer of the model."))
    lapply(seq_len(nrow(dd)), function(i) tags$div(class = "mb-2 pb-1 border-bottom",
      tags$div(class = "small fw-semibold", .ds_lab(dd, i)),
      if (length(v)) selectInput(paste0("drv_", i), NULL, c("Model's own maps" = "", v), width = "100%") else .help("No 05b maps in the chosen folder."),
      bslib::layout_columns(col_widths = c(6, 6),
        selectInput(paste0("drvop_", i), "Change the maps", c("No change" = "", "Add" = "+", "Multiply by" = "x")),
        numericInput(paste0("drvval_", i), "Value", 0, step = 0.1)))) })
  resp_tab <- reactive(ewer_builder_response_table(input$builder_out %||% ""))
  output$resp_ui <- renderUI({ m <- rv$model; rt <- resp_tab()
    if (is.null(m) || !nrow(m$responses)) return(.help("The model has no environmental response functions."))
    if (!nrow(rt)) return(.help("No 05c response functions in the chosen folder."))
    rt <- rt[!is.na(trap)]
    lapply(seq_len(nrow(m$responses)), function(i) { r <- m$responses[i]
      selectizeInput(paste0("resp_", i), sprintf("%s (x %g-%g%s)", r$func, r$x_min, r$x_max, if (!is.na(r$used_by) && nzchar(r$used_by)) paste0("; used by ", r$used_by) else ""),
                     c("Model's own function" = "", stats::setNames(rt$Title, rt$label)), width = "100%") }) })
  scenario <- reactive({ m <- rv$model; req(m)
    eff <- if (nrow(m$fleets)) stats::setNames(vapply(seq_len(nrow(m$fleets)), function(i) as.numeric(input[[paste0("eff_", i)]] %||% 1), 0), m$fleets$fleet) else numeric(0)
    mpa <- if (length(m$mpas)) stats::setNames(lapply(seq_along(m$mpas), function(i) list(mode = input[[paste0("mpa_mode_", i)]] %||% "model",
             map = input[[paste0("mpa_map_", i)]] %||% "",
             date = sprintf("%04d-%02d-01", as.integer(input[[paste0("mpa_year_", i)]] %||% 2025), as.integer(input[[paste0("mpa_month_", i)]] %||% 1)))), m$mpas) else list()
    rt <- resp_tab(); resp <- character(0)
    if (nrow(m$responses) && nrow(rt)) for (i in seq_len(nrow(m$responses))) { t <- input[[paste0("resp_", i)]] %||% ""
      if (nzchar(t)) resp[m$responses$func[i]] <- rt[Title == t, trap][1] }
    dd <- conn_ds(); drv <- character(0); mods <- list()
    if (nrow(dd)) for (i in seq_len(nrow(dd))) { v <- input[[paste0("drv_", i)]] %||% ""; if (nzchar(v)) drv[dd$dataset[i]] <- v
      op <- input[[paste0("drvop_", i)]] %||% ""; if (nzchar(op)) mods[[dd$dataset[i]]] <- list(op = op, value = as.numeric(input[[paste0("drvval_", i)]] %||% 0)) }
    nn <- function(x) if (is.null(x) || identical(x, "(none)")) "" else x      # "(none)" in the dropdowns = not used
    list(model_file = m$file, ecosim = input$ecosim %||% m$ecosim[1], timeseries = nn(input$timeseries), ecospace = nn(input$ecospace),
         years = input$years, spinup = input$spinup, save_first = input$save_first, ibm = input$ibm,
         drivers_file = nn(input$drivers_file), drivers_src = nn(input$drivers_file),
         effort = eff, mpa = mpa, responses = resp, builder_drivers = drv, drv_mods = mods)
  })
  ## the run uses its own driver file when maps are replaced or changed
  .use_run_drivers <- function(s) length(s$builder_drivers) || length(Filter(function(o) .mod_active(o), s$drv_mods))
  .mod_active <- function(o) !is.null(o) && o$op %in% c("+", "x") && is.finite(o$value) && !(o$op == "+" && o$value == 0) && !(o$op == "x" && o$value == 1)
  .final <- function(s) { if (.use_run_drivers(s)) s$drivers_file <- "_run/drivers_wmed.xml"; s }
  output$runinfo_preview <- renderText({ s <- scenario()
    mods <- Filter(.mod_active, s$drv_mods)
    paste0(jsonlite::toJSON(ewer_runinfo(.final(s)), auto_unbox = TRUE, pretty = TRUE),
           if (length(s$builder_drivers)) paste0("\n\n05b maps: ", paste(names(s$builder_drivers), "<-", s$builder_drivers, collapse = "; ")) else "",
           if (length(mods)) paste0("\nChanged maps: ", paste(names(mods), vapply(mods, function(o) paste(o$op, o$value), ""), collapse = "; ")) else "") })

  ## --- 3 Run ----------------------------------------------------------------------------
  ## runs wait in a queue and start when a place is free (b_par at a time)
  rv$queue <- list(); rv$active <- character(0)
  start_run <- function(q) {
    m <- rv$model; s <- q$s; extra <- NULL; notes <- character(0)
    if (.use_run_drivers(s)) {
      extra <- file.path(tempdir(), paste0("ewer_extra_", format(Sys.time(), "%H%M%S"), "_", sample.int(1e6, 1)))
      g <- if (nrow(m$grids) && nzchar(s$ecospace)) as.list(m$grids[scenario == s$ecospace][1]) else NULL
      notes <- tryCatch(ewer_builder_drivers(m$dir, s$drivers_src, s$builder_drivers, input$env_scen, extra, grid = g,
                                             mods = Filter(.mod_active, s$drv_mods)),
                        error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 20); NULL })
      if (is.null(notes)) return(NULL)
    }
    s <- .final(s)
    ewer_start(RUNS_DIR, m$dir, ewer_runinfo(s), label = q$label, extra_dir = extra,
               meta = list(ecospace = s$ecospace, ecosim = s$ecosim, years = s$years, notes = as.list(notes), batch = q$batch %||% "",
                           factors = q$factors %||% list(), effort = as.list(s$effort), responses = as.list(s$responses),
                           builder_drivers = as.list(s$builder_drivers), drivers_file = s$drivers_file, drivers_src = s$drivers_src,
                           drv_mods = Filter(.mod_active, s$drv_mods)))
  }
  ready <- function() {
    if (is.null(rv$model)) { showNotification("Load a model first (tab 1).", type = "error"); return(FALSE) }
    st <- ewer_status(); rv$status <- st
    if (!isTRUE(st$ok)) { st <- withProgress(message = "Downloading the runner image", value = 0.3, ewer_status(pull = TRUE)); rv$status <- st }
    if (!isTRUE(st$ok)) { showNotification(st$message, type = "error", duration = 15); return(FALSE) }
    TRUE
  }
  observeEvent(input$run, { if (!ready()) return()
    rv$queue <- c(rv$queue, list(list(s = scenario(), label = input$label %||% "")))
    showNotification("Run started: follow it here.", type = "message"); .go_tab("3 Run") })
  ## the scheduler: follows the active runs, starts queued ones
  observe({
    if (!length(rv$active) && !length(rv$queue)) return()
    invalidateLater(3000)
    isolate({
      for (id in rv$active) { mt <- ewer_poll(RUNS_DIR, id)
        if (!identical(mt$status, "running")) {
          rv$active <- setdiff(rv$active, id); rv$runs_tick <- rv$runs_tick + 1
          if (!identical(mt$status, "done") || !nzchar(mt$batch %||% ""))
            showNotification(paste("Run", mt$status, "-", id, if (!is.null(mt$error)) paste("-", mt$error) else ""),
                             type = if (mt$status == "done") "message" else "error", duration = 10) } }
      par <- max(1L, as.integer(input$b_par %||% 1))
      while (length(rv$queue) && length(rv$active) < par) {
        q <- rv$queue[[1]]; rv$queue <- rv$queue[-1]
        id <- start_run(q); if (!is.null(id)) { rv$active <- c(rv$active, id); rv$runs_tick <- rv$runs_tick + 1 }
      }
    })
  })
  output$run_state <- renderUI({ rv$runs_tick
    if (length(rv$active) || length(rv$queue))
      return(tags$p(class = "ewer-status text-primary", sprintf("Running: %d; waiting: %d", length(rv$active), length(rv$queue)), tags$br(),
                    tags$small(paste(rv$active, collapse = ", "))))
    r <- ewer_runs(RUNS_DIR); if (!nrow(r)) return(.help("No runs yet."))
    tags$p(class = paste("ewer-status", if (r$status[1] == "done") "text-success" else "text-danger"), "Last run: ", r$id[1], " - ", r$status[1]) })
  output$run_log <- renderText({ rv$runs_tick; if (length(rv$active)) invalidateLater(3000)
    r <- ewer_runs(RUNS_DIR); id <- if (length(rv$active)) rv$active[length(rv$active)] else if (nrow(r)) r$id[1] else NULL; if (is.null(id)) return("")
    f <- file.path(RUNS_DIR, id, "log.txt"); if (!file.exists(f)) return("(starting)")
    l <- readLines(f, warn = FALSE); l <- l[!grepl("Program\\[0\\] [A-Z_]+:", l)]   # not the container's environment variables
    paste(utils::tail(l, 60), collapse = "\n") })
  runs <- reactive({ rv$runs_tick; ewer_runs(RUNS_DIR) })
  output$runs_table <- renderTable({ r <- runs(); if (!nrow(r)) return(NULL); r[, .(id, label, batch, status, model, ecospace, started, note)] })
  observe({ r <- runs()
    r <- if (nrow(r)) r[status == "done"] else r
    ch <- if (nrow(r)) r$id else character(0)
    keep <- function(cur, dflt) if (!is.null(cur) && cur %in% ch) cur else dflt
    updateSelectInput(session, "res_run", choices = ch, selected = keep(isolate(input$res_run), ch[1]))
    updateSelectInput(session, "cmp_a", choices = ch, selected = keep(isolate(input$cmp_a), ch[min(2, length(ch))]))
    updateSelectInput(session, "cmp_b", choices = ch, selected = keep(isolate(input$cmp_b), ch[1])) })


  ## --- Batch: combinations ----------------------------------------------------------------
  .vals <- function(txt) { v <- suppressWarnings(as.numeric(trimws(strsplit(txt %||% "", ",")[[1]]))); unique(v[is.finite(v)]) }
  output$b_effort_ui <- renderUI({ m <- rv$model; if (is.null(m) || !nrow(m$fleets)) return(.help("No fleets."))
    lapply(seq_len(nrow(m$fleets)), function(i) textInput(paste0("beff_", i), m$fleets$fleet[i], "", placeholder = "e.g. 0.5, 1, 2")) })
  output$b_mpa_ui <- renderUI({ m <- rv$model; if (is.null(m) || !length(m$mpas)) return(.help("No closures."))
    lapply(seq_along(m$mpas), function(i) checkboxGroupInput(paste0("bmpa_", i), m$mpas[i],
      c("As in the model" = "model", "Open" = "open", "Closure map (as set above)" = "map"))) })
  output$b_drv_ui <- renderUI({ dd <- conn_ds(); if (!nrow(dd)) return(.help("No driver datasets."))
    lapply(seq_len(nrow(dd)), function(i) textInput(paste0("bdrv_", i), .ds_lab(dd, i), "", placeholder = "e.g. 0, 1, 2")) })
  ## every combination: one row per run; columns = the settings that vary
  combos <- reactive({ m <- rv$model; req(m); s <- scenario(); f <- list()
    for (i in seq_len(nrow(m$fleets))) { v <- .vals(input[[paste0("beff_", i)]]); if (length(v)) f[[paste0("effort: ", m$fleets$fleet[i])]] <- v }
    for (i in seq_along(m$mpas)) { v <- input[[paste0("bmpa_", i)]]; if (length(v)) f[[paste0("closure: ", m$mpas[i])]] <- v }
    dd <- conn_ds(); for (i in seq_len(nrow(dd))) { v <- .vals(input[[paste0("bdrv_", i)]]); if (length(v)) f[[paste0("change: ", dd$dataset[i])]] <- v }
    if (isTRUE(input$b_drv) && length(s$builder_drivers)) f[["05b driver maps"]] <- c("yes", "no")
    if (isTRUE(input$b_resp) && length(s$responses)) f[["05c response functions"]] <- c("yes", "no")
    yv <- .vals(input$b_years); if (length(yv)) f[["years"]] <- yv
    if (!length(f)) return(data.table())
    as.data.table(expand.grid(f, stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)) })
  output$b_count <- renderUI({ x <- combos(); if (!nrow(x)) return(.help("No values given: the batch would be the single run above."))
    tags$p(class = if (nrow(x) > 100) "text-danger fw-semibold" else "fw-semibold", nrow(x), " runs",
           if (nrow(x) > 100) " - many runs: each takes from seconds to minutes" else "") })
  output$b_table <- renderTable({ x <- combos(); if (!nrow(x)) return(NULL); utils::head(x, 30) })
  ## scenario of one combination
  .apply_combo <- function(s, row) {
    lab <- character(0)
    for (nm in names(row)) { v <- row[[nm]]
      if (startsWith(nm, "effort: ")) { fl <- sub("^effort: ", "", nm); s$effort[fl] <- as.numeric(v); lab <- c(lab, paste0(fl, " x", v)) }
      else if (startsWith(nm, "closure: ")) { mp <- sub("^closure: ", "", nm); s$mpa[[mp]]$mode <- v; lab <- c(lab, paste0(mp, " ", v)) }
      else if (startsWith(nm, "change: ")) { ds <- sub("^change: ", "", nm); o <- s$drv_mods[[ds]]
        op <- if (!is.null(o) && nzchar(o$op %||% "")) o$op else "+"; s$drv_mods[[ds]] <- list(op = op, value = as.numeric(v))
        lab <- c(lab, paste0(substr(ds, 1, 24), " ", op, v)) }
      else if (nm == "05b driver maps") { if (v == "no") s$builder_drivers <- character(0); lab <- c(lab, paste0("05b ", v)) }
      else if (nm == "05c response functions") { if (v == "no") s$responses <- character(0); lab <- c(lab, paste0("05c ", v)) }
      else if (nm == "years") { s$years <- as.integer(v); lab <- c(lab, paste0(v, " y")) } }
    list(s = s, label = paste(lab, collapse = ", "))
  }
  observeEvent(input$run_batch, { x <- combos(); if (!nrow(x)) { showNotification("Give at least one setting several values.", type = "warning"); return() }
    if (!ready()) return()
    b <- paste0(format(Sys.time(), "%Y%m%d_%H%M"), if (nzchar(input$label %||% "")) paste0(" ", input$label) else "")
    base <- scenario()
    q <- lapply(seq_len(nrow(x)), function(i) { row <- as.list(x[i]); a <- .apply_combo(base, row)
      list(s = a$s, label = a$label, batch = b, factors = row) })
    rv$queue <- c(rv$queue, q)
    showNotification(sprintf("Batch '%s': %d runs queued, %d at a time", b, length(q), as.integer(input$b_par %||% 1)), type = "message") })

  ## --- 6 Batch: all runs of a batch together ---------------------------------------------
  observe({ r <- runs(); b <- if (nrow(r)) unique(r[nzchar(batch), batch]) else character(0)
    updateSelectInput(session, "bt_batch", choices = b, selected = if (isolate(input$bt_batch) %in% b) isolate(input$bt_batch) else b[1]) })
  bt_runs <- reactive({ r <- runs(); req(nrow(r), input$bt_batch); r[batch == input$bt_batch & status == "done"] })
  observe({ r <- bt_runs(); ch <- stats::setNames(r$id, r$label)
    updateSelectInput(session, "bt_ref", choices = ch, selected = if (isolate(input$bt_ref) %in% ch) isolate(input$bt_ref) else ch[1]) })
  bt_data <- reactive({ r <- bt_runs(); req(nrow(r))
    rbindlist(lapply(seq_len(nrow(r)), function(i) { d <- run_data(r$id[i])
      x <- switch(input$bt_src, sim_b = d$sim_b[, .(year, group, value)], sim_c = d$sim_c[, .(year, group, value)],
                  spc_b = d$spc[what == "Biomass", .(year, group = name, value)])
      if (!nrow(x)) return(NULL); x[, `:=`(id = r$id[i], run = r$label[i])] })) })
  observe({ x <- bt_data(); g <- sort(unique(x$group))
    updateSelectInput(session, "bt_group", choices = g, selected = if (isolate(input$bt_group) %in% g) isolate(input$bt_group) else g[1]) })
  output$bt_ts <- renderPlot({ x <- bt_data(); req(nrow(x), input$bt_group); x <- x[group == input$bt_group & is.finite(value)]
    validate(need(nrow(x) > 0, "No values of this group."))
    x[, ref := id == input$bt_ref]
    ggplot(x, aes(year, value, group = id, colour = run)) + geom_line(data = x[ref == FALSE], linewidth = 0.7) +
      geom_line(data = x[ref == TRUE], colour = "black", linewidth = 1.4) +
      labs(title = paste(input$bt_group, "- all runs of the batch (black: reference)"), x = NULL, y = .unit(input$bt_src), colour = NULL) +
      wm_theme(base_size = 12) + theme(legend.position = "bottom") + guides(colour = guide_legend(ncol = 2)) })
  bt_last <- reactive({ x <- bt_data(); req(nrow(x), input$bt_ref)
    ly <- x[, .(ly = max(year)), by = id][, min(ly)]
    v <- x[abs(year - ly) < 0.5, .(value = mean(value)), by = .(id, run, group)]
    ref <- v[id == input$bt_ref, .(group, ref = value)]
    v <- merge(v, ref, by = "group", all.x = TRUE)[, pct := 100 * (value / ref - 1)]
    v[, year := floor(ly)][] })
  output$bt_heat <- renderPlot({ v <- bt_last(); req(nrow(v)); v <- v[is.finite(pct)]
    lim <- max(1, stats::quantile(abs(v$pct), 0.95, na.rm = TRUE))
    ggplot(v, aes(group, run, fill = pmax(-lim, pmin(lim, pct)))) + geom_tile(colour = "white") +
      geom_text(aes(label = sprintf("%+.0f", pct)), size = 3) +
      scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac", name = "% vs reference") +
      labs(title = sprintf("Change against the reference run, year %d", v$year[1]), x = NULL, y = NULL) +
      wm_theme(base_size = 12) + theme(axis.text.x = element_text(angle = 45, hjust = 1)) })
  output$bt_table <- renderTable({ v <- bt_last(); req(nrow(v)); dcast(v, run ~ group, value.var = "pct", fun.aggregate = function(z) round(mean(z), 1)) })
  output$bt_dl <- downloadHandler(function() paste0("batch_", gsub("[^A-Za-z0-9]+", "_", input$bt_batch), ".csv"),
                                  function(file) fwrite(bt_last()[, .(run, id, group, year, value, reference = ref, pct_vs_reference = round(pct, 2))], file))

  ## --- Results: inputs the run used ---------------------------------------------------------------
  ## Ecospace RunInfo / map CSV headers list the driver file and, per layer,
  ## the dataset connected to it: what EwE itself used
  output$inp_layers <- renderTable({ d <- run_data(input$res_run); req(d)
    f <- c(list.files(file.path(RUNS_DIR, d$id, "out"), "RunInfo\\.txt$", recursive = TRUE, full.names = TRUE),
           list.files(file.path(RUNS_DIR, d$id, "out"), "^EcospaceMapBiomass-.*\\.csv$", recursive = TRUE, full.names = TRUE))[1]
    validate(need(!is.na(f), "No Ecospace output in this run (Ecosim only, or the run failed)."))
    l <- readLines(f, n = 80, warn = FALSE); l <- l[grepl("^(Layer_|ExternalDataConfigFile|EcospaceScenario|MapRows|MapCols|MapCellSize|NoActiveCells)", l)]
    kv <- strsplit(l, ",", fixed = TRUE)
    data.table(setting = sub("^Layer_", "Layer: ", vapply(kv, `[`, "", 1)), value = vapply(kv, function(z) paste(z[-1], collapse = ","), "")) })
  output$inp_notes <- renderUI({ d <- run_data(input$res_run); req(d); n <- unlist(d$meta$notes); mods <- d$meta$drv_mods
    tagList(if (length(n)) tags$ul(class = "small", lapply(n, tags$li)),
            if (length(mods)) .help("Changed maps: ", paste(names(mods), vapply(mods, function(o) paste(o$op, o$value), ""), collapse = "; "))) })
  ## the driver file the run read: its own (extra/drivers_wmed.xml) or the model's
  run_drv <- reactive({ d <- run_data(input$res_run); req(d)
    own <- file.path(RUNS_DIR, d$id, "extra", "drivers_wmed.xml")
    f <- if (file.exists(own)) own else { df <- d$meta$drivers_file %||% ""; if (nzchar(df)) file.path(d$meta$model_dir, df) else NA_character_ }
    if (is.na(f) || !file.exists(f)) return(NULL)
    list(file = f, ds = ewer_driver_datasets(f), model_dir = d$meta$model_dir, extra = file.path(RUNS_DIR, d$id, "extra")) })
  observe({ r <- run_drv(); ds <- if (is.null(r)) character(0) else r$ds$dataset
    updateSelectInput(session, "inp_ds", choices = ds, selected = if (isolate(input$inp_ds) %in% ds) isolate(input$inp_ds) else ds[1]) })
  inp_files <- reactive({ r <- run_drv(); req(r, input$inp_ds)
    x <- paste(readLines(r$file, warn = FALSE), collapse = "\n")
    blk <- regmatches(x, regexpr(paste0("<Name>", gsub("([][().*+?^${}|\\\\])", "\\\\\\1", input$inp_ds), "</Name>.*?</Dataset>"), x))
    req(length(blk))
    src <- sub(".*<Source[^>]*>([^<]*)</Source>.*", "\\1", blk); rel <- grepl('IsRelative="True"', blk)
    dir <- if (rel) file.path(dirname(r$file), src) else if (startsWith(src, "/in/_run/")) file.path(r$extra, sub("^/in/_run/", "", src)) else
      if (startsWith(src, "/in/")) file.path(r$model_dir, sub("^/in/", "", src)) else src
    fl <- regmatches(blk, gregexpr('<File Date="[^"]+">[^<]+</File>', blk))[[1]]
    data.table(date = sub('<File Date="([^"]+)">.*', "\\1", fl), file = file.path(dir, sub('.*">([^<]+)</File>', "\\1", fl))) })
  output$inp_date_ui <- renderUI({ f <- inp_files(); req(nrow(f))
    selectInput("inp_date", "Date of the map", f$date, selected = f$date[1], width = "100%") })
  output$inp_map <- renderPlot({ f <- inp_files(); req(nrow(f), input$inp_date); p <- f[date == input$inp_date, file][1]
    validate(need(file.exists(p), paste("Map not found:", p)))
    a <- ewer_read_asc(p)
    ggplot(a, aes(x, y, fill = value)) + geom_tile() + coord_equal(expand = FALSE) + scale_fill_viridis_c(na.value = "grey92", name = NULL) +
      labs(title = paste(input$inp_ds, "-", input$inp_date), subtitle = p, x = NULL, y = NULL) + wm_theme(base_size = 12) })

  ## --- results of a run ---------------------------------------------------------------------
  .cache <- new.env()
  ## y-axis unit of a result source: Ecosim/Ecospace biomass t/km2, catch t/km2/year
  .unit <- function(src) if (identical(src, "sim_c")) "Catch (t/km2/year)" else "Biomass (t/km2)"
  run_data <- function(id) {
    if (is.null(id) || !nzchar(id)) return(NULL)
    if (!is.null(.cache[[id]])) return(.cache[[id]])
    rd <- file.path(RUNS_DIR, id); mt <- jsonlite::read_json(file.path(rd, "meta.json"))
    g <- tryCatch(ewer_model_info(mt$model_dir)$groups, error = function(e) data.table())
    od <- file.path(rd, "out")
    d <- list(id = id, meta = mt, sim_b = ewer_read_ecosim(od, "Biomass", g), sim_c = ewer_read_ecosim(od, "Catch", g),
              spc = ewer_read_ecospace_means(od), maps = ewer_ecospace_maps(od))
    assign(id, d, envir = .cache); d
  }
  ## --- Check a run in DiagnosEwE: the run's folders and its time series ----
  .diag <- new.env()
  observeEvent(input$to_diag, {
    id <- input$res_run; req(id)
    rd <- file.path(RUNS_DIR, id); mt <- jsonlite::read_json(file.path(rd, "meta.json"))
    ri <- tryCatch(jsonlite::read_json(file.path(rd, "config", "runinfo.json"))$Configuration, error = function(e) list())
    ts_name <- ri$EcosimTimeseries %||% 0
    obs <- ""
    if (!identical(ts_name, 0) && nzchar(as.character(ts_name)))
      obs <- tryCatch(ewer_timeseries_csv(mt$model_dir, file.path(rd, "timeseries_used.csv"), as.character(ts_name)),
                      error = function(e) { showNotification(paste("Time series not written:", conditionMessage(e)), type = "warning", duration = 10); "" })
    else showNotification("This run used no Ecosim time series: DiagnosEwE opens with the run, choose the observations there (or run again with a time-series dataset).", type = "warning", duration = 12)
    if (!requireNamespace("callr", quietly = TRUE)) return(showNotification("Install the R package callr (install.packages('callr')), or start DiagnosEwE with shiny::runApp('DiagnosEwE').", type = "error", duration = 15))
    if (is.null(.diag$proc) || !.diag$proc$is_alive()) {
      .diag$port <- httpuv::randomPort()
      .diag$proc <- callr::r_bg(function(dir, port) shiny::runApp(dir, port = port, host = "127.0.0.1", launch.browser = FALSE),
                                args = list(dir = file.path(.repo, "DiagnosEwE"), port = .diag$port), supervise = TRUE)
      up <- FALSE
      withProgress(message = "Starting DiagnosEwE", value = 0.2, for (i in 1:60) { Sys.sleep(0.5); incProgress(0.012)
        up <- isTRUE(tryCatch({ con <- url(sprintf("http://127.0.0.1:%d", .diag$port)); open(con); close(con); TRUE }, error = function(e) FALSE))
        if (up || !.diag$proc$is_alive()) break })
      if (!up) return(showNotification("DiagnosEwE did not start: run shiny::runApp('DiagnosEwE') to see why.", type = "error", duration = 15))
    }
    has_maps <- length(list.files(file.path(rd, "out"), "^EcospaceMapBiomass-.*\\.asc$", recursive = TRUE)) > 0
    esp <- if (has_maps) dirname(list.files(file.path(rd, "out"), "^EcospaceMapBiomass-.*\\.asc$", recursive = TRUE, full.names = TRUE)[1]) else ""
    q <- c(sim = file.path(rd, "out"), obs = obs, esp = esp, tab = "ecosim")
    session$sendCustomMessage("er_open_url", paste0(sprintf("http://127.0.0.1:%d/?", .diag$port),
                                                    paste0(names(q), "=", vapply(q, utils::URLencode, "", reserved = TRUE), collapse = "&")))
  })
  ## step -> year of the Ecospace maps (from the map CSVs)
  .step_year <- function(d) unique(d$spc[, .(step, year)])
  observe({ d <- run_data(input$res_run); req(d)
    gs <- unique(c(d$sim_b$group, d$spc[what == "Biomass", name]))
    updateSelectizeInput(session, "res_groups", choices = gs, selected = utils::head(gs, 6))
    nm <- sort(unique(d$maps[what == (input$map_what %||% "Biomass"), name]))
    updateSelectInput(session, "map_name", choices = nm, selected = if (isolate(input$map_name) %in% nm) isolate(input$map_name) else nm[1]) })
  output$map_year_ui <- renderUI({ d <- run_data(input$res_run); req(d)
    s <- sort(unique(d$maps[what == input$map_what & name == (input$map_name %||% ""), step])); if (!length(s)) return(.help("No maps saved."))
    sy <- .step_year(d); yy <- sy$year[match(s, sy$step)]; lab <- ifelse(is.na(yy), paste("step", s), sprintf("%.0f", floor(yy)))
    tagList(sliderInput("map_step_i", "Saved year (play to animate)", min = 1, max = length(s), value = length(s), step = 1, ticks = FALSE,
                        animate = animationOptions(interval = 900), width = "100%"),
            .help(paste0(length(s), " maps, ", lab[1], " to ", lab[length(lab)]))) })
  output$res_ts <- renderPlot({ d <- run_data(input$res_run); req(d, length(input$res_groups))
    sim <- if (input$res_what == "Biomass") d$sim_b else d$sim_c
    a <- sim[group %in% input$res_groups, .(year, group, value, source = "Ecosim")]
    b <- d$spc[what == input$res_what & name %in% input$res_groups, .(year, group = name, value, source = "Ecospace (mean of water cells, not area-weighted)")]
    x <- rbind(a, b)[!is.na(group) & is.finite(value)]
    validate(need(nrow(x) > 0, "No results of these groups in this run (did the run finish? see its log in tab 3)."))
    ggplot(x, aes(year, value, colour = source)) + geom_line(linewidth = 0.8) + facet_wrap(~group, scales = "free_y") +
      scale_colour_manual(values = c("Ecosim" = "#0b4f6c", "Ecospace (mean of water cells, not area-weighted)" = "#e07b00")) +
      labs(x = NULL, y = paste(input$res_what, if (input$res_what == "Catch") "(t/km2/year)" else "(t/km2)"), colour = NULL, title = paste(d$id, "-", input$res_what)) +
      wm_theme(base_size = 13) + theme(legend.position = "bottom")
  })
  output$res_map <- renderPlot({ d <- run_data(input$res_run); req(d, input$map_name)
    wv <- input$map_what; nv <- input$map_name
    s <- sort(unique(d$maps[what == wv & name == nv, step])); req(length(s))
    st <- s[min(max(1, input$map_step_i %||% length(s)), length(s))]
    mf <- list(file = d$maps[what == wv & name == nv & step == st, file][1], step = st)
    what <- wv; name <- nv
    a <- ewer_read_asc(mf$file); yy <- .step_year(d)[step == mf$step, year]
    ggplot(a, aes(x, y, fill = value)) + geom_tile() + coord_equal(expand = FALSE) +
      scale_fill_viridis_c(na.value = "grey92", name = what) +
      labs(title = sprintf("%s - %s, %s", name, what, if (length(yy)) sprintf("%.0f", floor(yy)) else paste("step", mf$step)), x = NULL, y = NULL) +
      wm_theme(base_size = 13)
  })

  ## --- 5 Compare ----------------------------------------------------------------------------
  observe({ a <- run_data(input$cmp_a); b <- run_data(input$cmp_b); req(a, b)
    gs <- intersect(unique(c(a$sim_b$group, a$spc$name)), unique(c(b$sim_b$group, b$spc$name)))
    updateSelectizeInput(session, "cmp_groups", choices = gs, selected = utils::head(gs, 6))
    nm <- intersect(unique(a$maps[what == input$cmp_map_what, name]), unique(b$maps[what == input$cmp_map_what, name]))
    updateSelectInput(session, "cmp_map_name", choices = sort(nm), selected = if (isolate(input$cmp_map_name) %in% nm) isolate(input$cmp_map_name) else sort(nm)[1]) })
  cmp_ts <- reactive({ a <- run_data(input$cmp_a); b <- run_data(input$cmp_b); req(a, b, length(input$cmp_groups))
    get1 <- function(d) switch(input$cmp_src, sim_b = d$sim_b[, .(year, group, value)], sim_c = d$sim_c[, .(year, group, value)],
                               spc_b = d$spc[what == "Biomass", .(year, group = name, value)])
    rbind(get1(a)[group %in% input$cmp_groups][, run := paste("A:", a$id)], get1(b)[group %in% input$cmp_groups][, run := paste("B:", b$id)]) })
  output$cmp_ts <- renderPlot({ x <- cmp_ts()[!is.na(group) & is.finite(value)]; validate(need(nrow(x) > 0, "No results of these groups in these runs."))
    ggplot(x, aes(year, value, colour = run, linewidth = run)) + geom_line() + facet_wrap(~group, scales = "free_y") +
      scale_colour_manual(values = stats::setNames(c("grey55", "#d73027"), sort(unique(x$run)))) +
      scale_linewidth_manual(values = stats::setNames(c(2, 0.8), sort(unique(x$run))), guide = "none") +
      labs(x = NULL, y = .unit(input$cmp_src), colour = NULL) + wm_theme(base_size = 13) + theme(legend.position = "bottom") })
  output$cmp_table <- renderTable({ x <- cmp_ts(); req(nrow(x))
    ly <- x[, .(ly = max(year)), by = run][, min(ly)]
    w <- dcast(x[abs(year - ly) < 0.5], group ~ substr(run, 1, 1), value.var = "value", fun.aggregate = mean)
    if (!all(c("A", "B") %in% names(w))) return(NULL)
    w[, `B vs A (%)` := round(100 * (B / A - 1), 1)][, year := floor(ly)][, .(group, year, A = signif(A, 4), B = signif(B, 4), `B vs A (%)`)] })
  output$cmp_year_ui <- renderUI({ a <- run_data(input$cmp_a); b <- run_data(input$cmp_b); req(a, b, input$cmp_map_name)
    s <- intersect(a$maps[what == input$cmp_map_what & name == input$cmp_map_name, step], b$maps[what == input$cmp_map_what & name == input$cmp_map_name, step])
    if (!length(s)) return(.help("No maps saved at the same steps in both runs."))
    sliderInput("cmp_step_i", "Year (map step)", min = 1, max = length(s), value = length(s), step = 1, ticks = FALSE, width = "100%",
                animate = animationOptions(interval = 900)) })
  output$cmp_map <- renderPlot({ a <- run_data(input$cmp_a); b <- run_data(input$cmp_b); req(a, b, input$cmp_map_name)
    w <- input$cmp_map_what; n <- input$cmp_map_name
    s <- sort(intersect(a$maps[what == w & name == n, step], b$maps[what == w & name == n, step])); req(length(s))
    st <- s[min(max(1, input$cmp_step_i %||% length(s)), length(s))]
    ma <- ewer_read_asc(a$maps[what == w & name == n & step == st, file][1]); mb <- ewer_read_asc(b$maps[what == w & name == n & step == st, file][1])
    yy <- .step_year(a)[step == st, year]; ttl <- sprintf("%s - %s, %s", n, w, if (length(yy)) sprintf("%.0f", floor(yy)) else paste("step", st))
    validate(need(nrow(ma) == nrow(mb) && isTRUE(all.equal(ma$x, mb$x)) && isTRUE(all.equal(ma$y, mb$y)),
                  "The two runs' maps are not on the same grid (different models or base maps): no cell-by-cell difference."))
    both <- rbind(ma[, panel := "A"], mb[, panel := "B"])
    dd <- ma[, .(x, y, diff = mb$value - value)]
    dlim <- max(abs(dd$diff), na.rm = TRUE); if (!is.finite(dlim) || dlim == 0) dlim <- 1
    g1 <- ggplot(both, aes(x, y, fill = value)) + geom_tile() + facet_wrap(~panel) + coord_equal(expand = FALSE) +
      scale_fill_viridis_c(na.value = "grey92", name = w) + labs(title = ttl, x = NULL, y = NULL) + wm_theme(base_size = 12) + theme(legend.position = "bottom")
    g2 <- ggplot(dd, aes(x, y, fill = diff)) + geom_tile() + coord_equal(expand = FALSE) +
      scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac", na.value = "grey92", name = "B - A", limits = c(-dlim, dlim)) +
      labs(title = "Difference", x = NULL, y = NULL) + wm_theme(base_size = 12) + theme(legend.position = "bottom")
    if (requireNamespace("patchwork", quietly = TRUE)) patchwork::wrap_plots(g1, g2, widths = c(2, 1)) else g1
  })
}

shinyApp(ui, server)
