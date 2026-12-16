## WMed-EwEbuilder - building Ecopath with Ecosim inputs for the Western Mediterranean
## (biomass, fisheries, P/B, Q/B, traits and diets). This file: runner/app.R
## =================================================================
## runner/app.R - WMed-EwE runner
## Created by: Daniel Vilas
##
## RUNS an EwE model (Ecopath -> Ecosim -> Ecospace) with the EwE automation
## runner in Docker, and shows and compares the results. Building the model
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
## Start it from R in the repository folder:  shiny::runApp("runner")
## Needs Docker Desktop running (on an Apple-silicon Mac with Rosetta on:
## Settings > General > "Use Rosetta for x86_64/amd64 emulation").
## Runs are kept in <out_dir>/ewe_runs/, the example model in <out_dir>/ewe_models/.
## =================================================================

suppressPackageStartupMessages({ library(shiny); library(data.table); library(ggplot2) })
.app_dir <- getwd()
.repo <- normalizePath(file.path(.app_dir, ".."))
source(file.path(.repo, "scripts", "lib_ewe_runner.R"))
out_dir <- tryCatch({ source(file.path(.repo, "scripts", "wmed_paths.R")); wmed_set_paths(git_dir = .repo, quiet = TRUE); get("out_dir", envir = .GlobalEnv) },
                    error = function(e) NA_character_)
if (is.null(out_dir) || is.na(out_dir)) out_dir <- path.expand("~/WMed_EwE_output")
RUNS_DIR <- file.path(out_dir, "ewe_runs"); MODELS_DIR <- file.path(out_dir, "ewe_models")
dir.create(RUNS_DIR, recursive = TRUE, showWarnings = FALSE)

.card <- function(title, ...) bslib::card(bslib::card_header(title), bslib::card_body(...))
.help <- function(...) tags$div(class = "text-muted small mb-2", ...)
VAR_LAB <- c(temp_surf = "Sea surface temperature", temp_bot = "Bottom temperature", sal_surf = "Surface salinity",
             npp = "Net primary production", phyto_c = "Phytoplankton carbon", phyto_large = "Large phytoplankton", phyto_small = "Small phytoplankton")

## dark navbar: navbar_options() in bslib >= 0.9, bg/inverse before
.nav_style <- if (exists("navbar_options", asNamespace("bslib"))) list(navbar_options = bslib::navbar_options(bg = "#0b4f6c", theme = "dark")) else
  list(bg = "#0b4f6c", inverse = TRUE)
ui <- do.call(bslib::page_navbar, c(.nav_style, list(
  title = "WMed-EwE runner", id = "nav", fillable = FALSE,
  theme = bslib::bs_theme(version = 5, primary = "#0b4f6c"),
  header = tags$style(HTML(".shiny-notification{position:fixed;top:70px;right:16px} pre{max-height:420px;overflow:auto;font-size:.75rem}
                            .table{font-size:.82rem} .ewer-status{font-weight:600}")),
  bslib::nav_panel("1 Model",
    bslib::layout_columns(col_widths = c(5, 7),
      .card("Runner",
        .help("The EwE automation runner (Eii.Ecopath.Runner) runs in Docker. Start Docker Desktop first. ",
              "On an Apple-silicon Mac turn on Rosetta in Docker Desktop (Settings > General)."),
        uiOutput("docker_status"),
        actionButton("check", "Check Docker", class = "btn-sm btn-outline-primary"),
        actionButton("pull", "Download the runner image", class = "btn-sm btn-outline-secondary")),
      .card("Model",
        .help("A folder with the EwE model as .eiixml (in EwE: save the model as XML) and the files it uses: driver files (.xml), maps (.asc), vulnerability files."),
        textInput("model_dir", "Model folder", value = "", width = "100%", placeholder = "/path/to/model folder"),
        actionButton("load", "Load model", class = "btn-primary btn-sm"),
        actionButton("example", "Use the example model (Anchovy Bay)", class = "btn-sm btn-outline-secondary"),
        tags$hr(), uiOutput("model_summary"))),
    .card("What the model has", uiOutput("model_tables"))),
  bslib::nav_panel("2 Scenario",
    bslib::layout_columns(col_widths = c(4, 4, 4),
      .card("Scenario and years",
        textInput("label", "Run name", value = "", placeholder = "e.g. base, closure 2025"),
        selectInput("ecosim", "Ecosim scenario", choices = NULL),
        selectInput("timeseries", "Ecosim time series", choices = NULL),
        selectInput("ecospace", "Ecospace scenario", choices = NULL),
        numericInput("years", "Years to run", 50, min = 1, max = 300),
        numericInput("spinup", "Ecospace spin-up years", 10, min = 0, max = 100),
        numericInput("save_first", "Save Ecospace maps from year", 2000, min = 1800, max = 2300),
        checkboxInput("ibm", "Ecospace: individual-based stanzas (IBM)", TRUE),
        selectInput("drivers_file", "Driver file (spatial-temporal data)", choices = NULL)),
      .card("Fishing and closures",
        .help("Effort of each fleet relative to the model (1 = as in the model), the whole run."),
        uiOutput("effort_ui"), tags$hr(),
        .help("Closures (MPAs) of the Ecospace scenario."),
        uiOutput("mpa_ui")),
      .card("WMed-EwEbuilder inputs",
        textInput("builder_out", "WMed-EwEbuilder output folder", value = out_dir, width = "100%"),
        selectInput("env_scen", "Environment scenario (05b / 05s)", choices = NULL),
        tags$b("Driver maps (05b)"),
        .help("A dataset of the driver file can take the 05b monthly maps instead of its own. The 05b maps must be on the model's base map grid."),
        uiOutput("drv_map_ui"), tags$hr(),
        tags$b("Response functions (05c)"),
        .help("A response function of the model can take the AquaMaps envelope of an FG (trapezoid Min, PrefMin, PrefMax, Max) from 05c."),
        uiOutput("resp_ui"))),
    .card("Run-info that will be sent to the runner", verbatimTextOutput("runinfo_preview"))),
  bslib::nav_panel("3 Run",
    bslib::layout_columns(col_widths = c(4, 8),
      .card("Run",
        actionButton("run", "Run", class = "btn-primary btn-lg", width = "100%"),
        tags$div(class = "mt-2", uiOutput("run_state")),
        .help("A run goes on in the background; the log updates every few seconds.")),
      .card("Log of the run", verbatimTextOutput("run_log"))),
    .card("Runs", tableOutput("runs_table"))),
  bslib::nav_panel("4 Results",
    bslib::layout_columns(col_widths = c(3, 9),
      .card("Show",
        selectInput("res_run", "Run", choices = NULL),
        selectizeInput("res_groups", "Groups", choices = NULL, multiple = TRUE),
        radioButtons("res_what", "Time series", c("Biomass", "Catch"), inline = TRUE),
        tags$hr(),
        selectInput("map_what", "Map", c("Biomass", "Catch", "Effort")),
        selectInput("map_name", "Group or fleet", choices = NULL),
        uiOutput("map_year_ui")),
      bslib::navset_card_tab(
        bslib::nav_panel("Time series", plotOutput("res_ts", height = "560px")),
        bslib::nav_panel("Map", plotOutput("res_map", height = "560px"))))),
  bslib::nav_panel("5 Compare",
    bslib::layout_columns(col_widths = c(3, 9),
      .card("Runs",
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
        bslib::nav_panel("Maps", plotOutput("cmp_map", height = "520px")))))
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
    updateSelectInput(session, "timeseries", choices = c("None" = "", m$timeseries))
    updateSelectInput(session, "ecospace", choices = c("None (Ecosim only)" = "", m$ecospace), selected = m$ecospace[1] %||% "")
    updateSelectInput(session, "drivers_file", choices = c("None" = "", m$driver_files), selected = m$driver_files[1] %||% "")
    showNotification(paste("Model loaded:", m$file), type = "message")
  }
  observeEvent(input$load, { req(nzchar(input$model_dir)); load_model(input$model_dir) })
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
  output$model_tables <- renderUI({ m <- rv$model; if (is.null(m)) return(NULL)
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
    maps <- list.files(m$dir, "\\.asc$", recursive = TRUE)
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
  conn_ds <- reactive({ m <- rv$model; f <- input$drivers_file
    if (is.null(m) || is.null(f) || !nzchar(f)) return(data.table())
    dd <- ewer_driver_datasets(file.path(m$dir, f))
    if (nrow(m$connections)) dd <- merge(dd, m$connections[, .(guid, layer, connected_as = variable)], by = "guid", all.x = FALSE) else dd <- dd[0]
    dd[variable %in% c("LayerDriver", "LayerBiomassForcing", "LayerBiomassRelativeForcing")] })
  output$drv_map_ui <- renderUI({ dd <- conn_ds(); v <- b_vars()
    if (!nrow(dd)) return(.help("No dataset of the driver file is connected to a layer of the model."))
    if (!length(v)) return(.help("No 05b maps in the chosen folder."))
    lapply(seq_len(nrow(dd)), function(i) selectInput(paste0("drv_", i), paste0(if (is.na(dd$layer[i])) sub("^Layer", "", dd$connected_as[i]) else dd$layer[i], " - ", dd$dataset[i]),
                                                       c("Model's own maps" = "", v), width = "100%")) })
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
    dd <- conn_ds(); drv <- character(0)
    if (nrow(dd)) for (i in seq_len(nrow(dd))) { v <- input[[paste0("drv_", i)]] %||% ""; if (nzchar(v)) drv[dd$dataset[i]] <- v }
    list(model_file = m$file, ecosim = input$ecosim %||% m$ecosim[1], timeseries = input$timeseries %||% "", ecospace = input$ecospace %||% "",
         years = input$years, spinup = input$spinup, save_first = input$save_first, ibm = input$ibm,
         drivers_file = if (length(drv)) "_run/drivers_wmed.xml" else input$drivers_file %||% "",
         effort = eff, mpa = mpa, responses = resp, builder_drivers = drv)
  })
  output$runinfo_preview <- renderText({ s <- scenario()
    paste0(jsonlite::toJSON(ewer_runinfo(s), auto_unbox = TRUE, pretty = TRUE),
           if (length(s$builder_drivers)) paste0("\n\n05b maps: ", paste(names(s$builder_drivers), "<-", s$builder_drivers, collapse = "; ")) else "") })

  ## --- 3 Run ----------------------------------------------------------------------------
  observeEvent(input$run, {
    m <- rv$model; if (is.null(m)) { showNotification("Load a model first (tab 1).", type = "error"); return() }
    st <- ewer_status(); rv$status <- st
    if (!isTRUE(st$ok)) { st <- withProgress(message = "Downloading the runner image", value = 0.3, ewer_status(pull = TRUE)); rv$status <- st }
    if (!isTRUE(st$ok)) { showNotification(st$message, type = "error", duration = 15); return() }
    s <- scenario(); extra <- NULL; notes <- character(0)
    if (length(s$builder_drivers)) {
      extra <- file.path(tempdir(), paste0("ewer_extra_", as.integer(Sys.time())))
      notes <- tryCatch(ewer_builder_drivers(m$dir, input$drivers_file, s$builder_drivers, input$env_scen, extra),
                        error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 20); NULL })
      if (is.null(notes)) return()
    }
    id <- ewer_start(RUNS_DIR, m$dir, ewer_runinfo(s), label = input$label %||% "", extra_dir = extra,
                     meta = list(ecospace = s$ecospace, ecosim = s$ecosim, years = s$years, notes = as.list(notes),
                                 effort = as.list(s$effort), responses = as.list(s$responses), builder_drivers = as.list(s$builder_drivers)))
    rv$running <- id; rv$runs_tick <- rv$runs_tick + 1
    showNotification(paste("Run started:", id), type = "message")
  })
  observe({ id <- rv$running; req(id); invalidateLater(3000)
    mt <- isolate(ewer_poll(RUNS_DIR, id))
    if (!identical(mt$status, "running")) { isolate({ rv$running <- NULL; rv$runs_tick <- rv$runs_tick + 1 })
      showNotification(paste("Run", mt$status, if (!is.null(mt$error)) paste("-", mt$error) else ""), type = if (mt$status == "done") "message" else "error", duration = 12) } })
  output$run_state <- renderUI({ rv$runs_tick; id <- rv$running
    if (!is.null(id)) return(tags$p(class = "ewer-status text-primary", "Running: ", id))
    r <- ewer_runs(RUNS_DIR); if (!nrow(r)) return(.help("No runs yet."))
    tags$p(class = paste("ewer-status", if (r$status[1] == "done") "text-success" else "text-danger"), "Last run: ", r$id[1], " - ", r$status[1]) })
  output$run_log <- renderText({ rv$runs_tick; if (!is.null(rv$running)) invalidateLater(3000)
    r <- ewer_runs(RUNS_DIR); id <- rv$running %||% (if (nrow(r)) r$id[1] else NULL); if (is.null(id)) return("")
    f <- file.path(RUNS_DIR, id, "log.txt"); if (!file.exists(f)) return("(starting)")
    l <- readLines(f, warn = FALSE); l <- l[!grepl("Program\\[0\\] [A-Z_]+:", l)]   # not the container's environment variables
    paste(utils::tail(l, 60), collapse = "\n") })
  runs <- reactive({ rv$runs_tick; ewer_runs(RUNS_DIR) })
  output$runs_table <- renderTable(runs()[, .(id, label, status, model, ecospace, started, note)])
  observe({ r <- runs()
    r <- if (nrow(r)) r[status == "done"] else r
    ch <- if (nrow(r)) r$id else character(0)
    keep <- function(cur, dflt) if (!is.null(cur) && cur %in% ch) cur else dflt
    updateSelectInput(session, "res_run", choices = ch, selected = keep(isolate(input$res_run), ch[1]))
    updateSelectInput(session, "cmp_a", choices = ch, selected = keep(isolate(input$cmp_a), ch[min(2, length(ch))]))
    updateSelectInput(session, "cmp_b", choices = ch, selected = keep(isolate(input$cmp_b), ch[1])) })

  ## --- results of a run ---------------------------------------------------------------------
  .cache <- new.env()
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
    b <- d$spc[what == input$res_what & name %in% input$res_groups, .(year, group = name, value, source = "Ecospace (mean over cells)")]
    x <- rbind(a, b); req(nrow(x))
    ggplot(x, aes(year, value, colour = source)) + geom_line(linewidth = 0.8) + facet_wrap(~group, scales = "free_y") +
      scale_colour_manual(values = c("Ecosim" = "#0b4f6c", "Ecospace (mean over cells)" = "#e07b00")) +
      labs(x = NULL, y = paste(input$res_what, "(t/km2)"), colour = NULL, title = paste(d$id, "-", input$res_what)) +
      theme_minimal(base_size = 13) + theme(legend.position = "bottom")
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
      theme_minimal(base_size = 13)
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
  output$cmp_ts <- renderPlot({ x <- cmp_ts(); req(nrow(x))
    ggplot(x, aes(year, value, colour = run, linewidth = run)) + geom_line() + facet_wrap(~group, scales = "free_y") +
      scale_colour_manual(values = stats::setNames(c("grey55", "#d73027"), sort(unique(x$run)))) +
      scale_linewidth_manual(values = stats::setNames(c(2, 0.8), sort(unique(x$run))), guide = "none") +
      labs(x = NULL, y = "t/km2", colour = NULL) + theme_minimal(base_size = 13) + theme(legend.position = "bottom") })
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
    both <- rbind(ma[, panel := "A"], mb[, panel := "B"])
    dd <- ma[, .(x, y, diff = mb$value - value)]
    g1 <- ggplot(both, aes(x, y, fill = value)) + geom_tile() + facet_wrap(~panel) + coord_equal(expand = FALSE) +
      scale_fill_viridis_c(na.value = "grey92", name = w) + labs(title = ttl, x = NULL, y = NULL) + theme_minimal(base_size = 12) + theme(legend.position = "bottom")
    g2 <- ggplot(dd, aes(x, y, fill = diff)) + geom_tile() + coord_equal(expand = FALSE) +
      scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac", na.value = "grey92", name = "B - A") +
      labs(title = "Difference", x = NULL, y = NULL) + theme_minimal(base_size = 12) + theme(legend.position = "bottom")
    if (requireNamespace("patchwork", quietly = TRUE)) patchwork::wrap_plots(g1, g2, widths = c(2, 1)) else g1
  })
}

shinyApp(ui, server)
