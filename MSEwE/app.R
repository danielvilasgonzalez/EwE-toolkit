## EwE tool suite - MSEwE. This file: MSEwE/app.R
## =================================================================
## MSEwE - closed-loop management strategy evaluation of EwE models
## Created by: Daniel Vilas
##
## Simulates management of a stock inside an EwE food web: each year the
## stock is assessed with error, a harvest rule sets fishing, governance
## (compliance, inertia; Armitage et al. 2019, BioScience 69:523) turns it
## into the fishing that happens, and the model runs one more year. The
## engine is Rpath (NOAA), which reads the EwE model file and runs Ecosim one
## year at a time. EwE itself (through EwERunner, Docker) can be the engine
## of a few cases and checks Rpath. Functions: MSEwE/lib_mse.R, lib_mse_ewe.R.
##
##   1 Model              the EwE model (.eiixml); Rpath against EwE
##                        (Ecopath; Ecosim with the same effort)
##   2 Operating models   versions of the model (vulnerabilities), years,
##                        recruitment variability
##   3 Management         stock, fleets, reference points (B0, Fmsy), rules,
##                        assessment error
##   4 Governance         compliance and inertia grid, per-fleet compliance
##   5 Run                the design in the background (engine Rpath, or EwE
##                        restarted each simulated year); its log
##   6 Results            performance by governance cell, trajectories
##   7 To Ecospace        effort of chosen cases for EwERunner; one replicate
##                        of a cell run again in EwE, to check Rpath
##
## Start it from R in the repository folder:  shiny::runApp("MSEwE")
## Needs Rpath:  remotes::install_github("NOAA-EDAB/Rpath")
## Designs are kept in <out_dir>/mse_runs/.
## =================================================================

suppressPackageStartupMessages({ library(shiny); library(data.table); library(ggplot2) })
.app_dir <- getwd()
.repo <- local({ d <- normalizePath(.app_dir); for (i in 1:5) { if (file.exists(file.path(d, "MSEwE", "lib_mse.R"))) break; d <- dirname(d) }; d })
source(file.path(.repo, "MSEwE", "lib_mse.R"))
options(msewe.repo = .repo)
source(file.path(.repo, "MSEwE", "lib_mse_ewe.R"))
source(file.path(.repo, "shared", "suite_style.R"))
source(file.path(.repo, "shared", "figure_style.R"))
renderPlot <- wm_render_plot
out_dir <- tryCatch({ source(file.path(.repo, "WMed-EwEbuilder", "wmed_paths.R")); wmed_set_paths(git_dir = .repo, quiet = TRUE); get("out_dir", envir = .GlobalEnv) },
                    error = function(e) NA_character_)
if (is.null(out_dir) || is.na(out_dir)) out_dir <- path.expand("~/WMed_EwE_output")
RUNS_DIR <- file.path(out_dir, "mse_runs"); MODELS_DIR <- file.path(out_dir, "ewe_models")
EWE_RUNS <- file.path(RUNS_DIR, "_ewe")                    # EwE runs of the checks and of the EwE engine
dir.create(EWE_RUNS, recursive = TRUE, showWarnings = FALSE)
HAS_RPATH <- requireNamespace("Rpath", quietly = TRUE)

.card <- function(title, ..., step = NULL, icon = NULL) suite_card(title, ..., step = step, icon = icon)
.help <- function(...) tags$div(class = "text-muted small mb-2", ...)
.vals <- function(x) { v <- suppressWarnings(as.numeric(trimws(unlist(strsplit(x %||% "", "[,; ]+"))))); v[is.finite(v)] }
.example_model <- function() { f <- list.files(MODELS_DIR, "AnchovyBay\\.eiixml$", recursive = TRUE, full.names = TRUE); if (length(f)) f[1] else "" }
MEASURES <- c(P_below_Blim = "Probability below Blim", P_closed = "Share of years closed", mean_catch = "Mean catch (t/km\u00b2)",
              AAV = "Catch variation (AAV)", mean_B_rel = "Mean biomass / B0", final_B_rel = "Final biomass / B0")
APP <- if ("msewe" %in% names(SUITE_PALETTE)) "msewe" else "ewerunner"

.nav_style <- if (exists("navbar_options", asNamespace("bslib"))) list(navbar_options = bslib::navbar_options(bg = SUITE_PALETTE[[APP]][["dark"]], theme = "dark")) else
  list(bg = SUITE_PALETTE[[APP]][["dark"]], inverse = TRUE)
ui <- do.call(bslib::page_navbar, c(.nav_style, list(
  title = suite_brand(APP), window_title = "MSEwE", id = "nav", fillable = FALSE, theme = suite_theme(APP),
  header = tagList(suite_page_parts(APP, .repo, "Closed-loop management strategy evaluation of EwE models"),
                   tags$style(HTML(".shiny-notification{position:fixed;top:70px;right:16px} pre{max-height:420px;overflow:auto;font-size:.75rem;border-radius:8px;background:#f6f8fa;padding:.6rem} .table{font-size:.82rem}")),
                   if (!HAS_RPATH) tags$div(class = "alert alert-warning m-3", "Rpath is not installed. Install it once from R: ",
                                             tags$code("remotes::install_github(\"NOAA-EDAB/Rpath\")"), ", then restart MSEwE.")),
  bslib::nav_panel(suite_tab("1", "Model"), value = "1 Model",
    bslib::layout_columns(col_widths = c(5, 7),
      .card("EwE model", step = "1", icon = "\U0001f41f",
        .help("The EwE model as .eiixml (in EwE: save the model as XML), balanced, with its calibrated Ecosim scenario. Rpath reads groups, diets, fleets, stanzas and the scenario's vulnerabilities."),
        textInput("model_file", "Model file (.eiixml)", value = "", width = "100%", placeholder = "/path/to/model.eiixml"),
        textInput("ecosim_scen", "Ecosim scenario (name or number)", value = "1"),
        actionButton("load", "Load model", class = "btn-primary btn-sm"),
        actionButton("example", "Use the example model (Anchovy Bay)", class = "btn-sm btn-outline-secondary"),
        tags$hr(), uiOutput("model_summary")),
      .card("Rpath against EwE (Ecopath)", step = "1", icon = "\u2696\ufe0f",
        .help("Rpath balances the model again. Give EwE's own Ecopath biomass to compare (a csv with columns group and B, e.g. the first year of an EwE run); without it, the groups and Rpath's values are listed."),
        fileInput("ewe_b", "EwE biomass (csv, optional)", accept = ".csv"),
        DT::DTOutput("cmp_tab"))),
    .card("Rpath against EwE (Ecosim, the same effort)", step = "1", icon = "⚖️",
      .help("Runs the model 30 years in Rpath and in EwE itself (EwERunner, needs Docker), with the same effort of every fleet: Ecopath effort for 10 years, x 1.5 for 10, x 0.5 for 10. ",
            "Small differences are expected (Rpath re-implements Ecosim); large ones point at a setting of the Ecosim scenario that Rpath does not read, e.g. forcing functions."),
      actionButton("cmp_sim", "Run both and compare", class = "btn-sm btn-outline-primary"), tags$hr(),
      bslib::layout_columns(col_widths = c(5, 7), DT::DTOutput("cmp_sim_tab"), plotOutput("cmp_sim_plot", height = "520px")))),
  bslib::nav_panel(suite_tab("2", "Operating models"), value = "2 Operating models",
    bslib::layout_columns(col_widths = c(5, 7),
      .card("Versions of the model", step = "2", icon = "\U0001f9ec",
        .help("Each operating model is the EwE model with its vulnerabilities scaled: v' = 1 + (v - 1) x scale. 1 = as in EwE; below 1 = more bottom-up (prey limit predators less); above 1 = more top-down. Use the versions that pass the hold-out check in DiagnosEwE."),
        textInput("om_scales", "Vulnerability scales (one operating model each)", value = "1, 0.5, 2"),
        numericInput("nyears", "Years simulated (after the burn-in)", 25, min = 5, max = 100),
        numericInput("burnin", "Burn-in years (base fishing)", 5, min = 1, max = 50),
        numericInput("rec_sd", "Recruitment variability (log SD)", 0.3, min = 0, max = 2, step = 0.05),
        .help("Recruitment variability multiplies the stock's recruitment each year (stanza groups) or its other mortality (other groups).")),
      .card("Reference points of each operating model", step = "2", icon = "\U0001f3af",
        .help("B0: the stock's biomass with its fleets not fishing; Fmsy: the F of the largest equilibrium catch, both from 60-year runs of the operating model. Choose the stock in 3 Management first."),
        actionButton("refpts", "Compute reference points", class = "btn-sm btn-outline-primary"),
        tableOutput("rp_tab"), plotOutput("rp_plot", height = "320px")))),
  bslib::nav_panel(suite_tab("3", "Management"), value = "3 Management",
    bslib::layout_columns(col_widths = c(5, 7),
      .card("Stock and fleets", step = "3", icon = "\U0001f3a3",
        .help("The managed stock (several groups for a stock with stanzas, e.g. juvenile and adult hake) and the fleets whose effort the rule sets (by default those that catch it)."),
        selectizeInput("stock", "Stock (groups)", choices = NULL, multiple = TRUE),
        selectizeInput("fleets", "Fleets managed", choices = NULL, multiple = TRUE)),
      .card("Harvest rules", step = "3", icon = "\U0001f4dc",
        .help("Each ticked rule is run in every operating model and governance cell. F target: F = F x Fmsy, lowered linearly below the trigger (as the EU western Mediterranean plan). Closure: harvest rate up to hmax, closed below Bclose (Armitage et al. 2019). Path: effort multipliers by year, e.g. fishing-day cuts. Status quo: Ecopath fishing."),
        checkboxGroupInput("rules", NULL, c("Status quo" = "status_quo", "F target with trigger" = "ftarget", "Closure below Bclose" = "closure", "Effort path" = "path"),
                           selected = c("status_quo", "ftarget", "closure"), inline = TRUE),
        bslib::layout_columns(col_widths = c(6, 6),
          tagList(numericInput("F_rel", "F target (x Fmsy)", 1, min = 0, step = 0.1), numericInput("Btrig", "Trigger (x B0)", 0.5, min = 0, max = 1, step = 0.05)),
          tagList(numericInput("hmax", "Closure rule: max harvest rate", 0.25, min = 0, max = 0.9, step = 0.05), numericInput("Bclose", "Closure below (x B0)", 0.3, min = 0, max = 1, step = 0.05))),
        textInput("path_m", "Effort path (multipliers by year, last value held)", value = "1, 0.9, 0.81, 0.73, 0.66, 0.6"),
        tags$hr(), tags$b("Assessment error"),
        bslib::layout_columns(col_widths = c(6, 6), numericInput("cv", "CV of the estimate", 0.3, min = 0, max = 2, step = 0.05),
                              numericInput("rho", "Autocorrelation", 0.5, min = 0, max = 0.99, step = 0.05)),
        numericInput("Blim", "Blim for the risk measure (x B0)", 0.2, min = 0, max = 1, step = 0.05)))),
  bslib::nav_panel(suite_tab("4", "Governance"), value = "4 Governance",
    bslib::layout_columns(col_widths = c(6, 6),
      .card("Compliance and inertia", step = "4", icon = "\U0001f3db\ufe0f",
        .help("Compliance c: actual effort = allowed effort / c (1 = rules followed; 0.7 = 43% more fishing than allowed); when a fishery is closed, (1 - c) of the last open effort goes on. ",
              "Inertia: allowed = inertia x last year's allowed + (1 - inertia) x the rule (0 = managers follow the rule at once). ",
              "Anchor the ranges in data where you can: unreported catch, the F history against reference points, fishing days against the plan."),
        textInput("comp", "Compliance values", value = "1, 0.9, 0.8, 0.7, 0.6"),
        textInput("iner", "Inertia values", value = "0, 0.2, 0.4, 0.6, 0.8"),
        numericInput("nrep", "Replicates per cell", 100, min = 5, max = 2000, step = 5)),
      .card("Compliance by fleet (optional)", step = "4", icon = "\U0001f6a2",
        .help("A factor per fleet multiplied with the cell's compliance (capped at 1), e.g. 1.1 for a fleet that complies more than the others; empty = the same compliance for all."),
        uiOutput("comp_fleet_ui"), tags$hr(), uiOutput("design_size")))),
  bslib::nav_panel(suite_tab("5", "Run"), value = "5 Run",
    .card("Run the design", step = "5", icon = "\u25b6\ufe0f",
      .help("The design runs in the background (you can close the page); results are kept in ", tags$code(RUNS_DIR), "."),
      textInput("run_name", "Name", value = ""),
      radioButtons("engine", "Engine", c("Rpath: fast, for the whole design" = "rpath",
                                         "EwE itself (EwERunner, Docker): exact but slow, one EwE run per simulated year; for a few cases" = "ewe")),
      .help("With EwE: one operating model (the model's own vulnerabilities), no recruitment variability (EwE runs as saved), so replicates differ in assessment error only."),
      numericInput("cores", "Cores", max(1, min(8, parallel::detectCores() - 1)), min = 1, max = 64),
      actionButton("go", "Start", class = "btn-primary"), tags$hr(),
      uiOutput("run_status"), verbatimTextOutput("run_log"))),
  bslib::nav_panel(suite_tab("6", "Results"), value = "6 Results",
    bslib::layout_columns(col_widths = c(3, 9),
      .card("Design", step = "6", icon = "\U0001f4c2",
        selectInput("res_run", "Design", choices = NULL), actionButton("res_refresh", "Refresh the list", class = "btn-sm btn-outline-secondary"),
        selectInput("res_measure", "Measure", stats::setNames(names(MEASURES), MEASURES)),
        selectInput("res_om", "Operating model", choices = NULL), downloadButton("dl_perf", "Performance table (csv)", class = "btn-sm btn-outline-secondary"),
        tags$hr(), tableOutput("res_refs")),
      tagList(
        .card("Governance grid", step = "6", icon = "\U0001f5fa\ufe0f",
          .help("Each cell: the mean over the replicates and years of one compliance x inertia combination (as Fig. 3 of Armitage et al. 2019); one panel per rule."),
          plotOutput("grid_plot", height = "420px")),
        .card("Trajectories of one cell", step = "6", icon = "\U0001f4c8",
          bslib::layout_columns(col_widths = c(4, 4, 4), selectInput("tr_rule", "Rule", NULL), selectInput("tr_comp", "Compliance", NULL), selectInput("tr_iner", "Inertia", NULL)),
          .help("Median and 80% band over the replicates: true biomass / B0 (the line at Blim), catch, and allowed and actual effort multipliers."),
          plotOutput("traj_plot", height = "460px"))))),
  bslib::nav_panel(suite_tab("7", "To Ecospace"), value = "7 To Ecospace",
    .card("Effort of chosen cases for Ecospace (EwERunner)", step = "7", icon = "\U0001f30d",
      .help("The median effort multiplier by year of the cell shown in 6 Results (rule, compliance, inertia, operating model). EwERunner takes one multiplier per fleet for a whole run: use the mean, or the csv by year when the runner takes yearly effort."),
      tableOutput("eff_tab"), downloadButton("dl_eff", "Effort by year (csv)", class = "btn-sm btn-outline-secondary")),
    .card("Check this cell in EwE", step = "7", icon = "⚖️",
      .help("One replicate of the cell shown in 6 Results (same rule, compliance, inertia and assessment error; no recruitment variability) in Rpath, then its effort path run in EwE itself (EwERunner, Docker). ",
            "If EwE gives the same biomass and catch under the same effort, the decisions of the loop hold for EwE too. Needs the design's model loaded in 1 Model."),
      actionButton("chk_cell", "Run the check", class = "btn-sm btn-outline-primary"), tags$hr(),
      uiOutput("chk_msg"), plotOutput("chk_plot", height = "420px")))
)))

server <- function(input, output, session) {
  rv <- reactiveValues(model = NULL, rp = NULL, proc = NULL, run_dir = NULL, design = NULL, cmp_sim = NULL, chk = NULL)

  observeEvent(input$example, { f <- .example_model(); if (!nzchar(f)) return(showNotification("No Anchovy Bay model in ewe_models (EwERunner downloads it).", type = "warning"))
    updateTextInput(session, "model_file", value = f) })
  observeEvent(input$load, {
    req(HAS_RPATH); f <- trimws(input$model_file); if (!file.exists(f)) return(showNotification("File not found.", type = "error"))
    sc <- suppressWarnings(as.numeric(input$ecosim_scen)); sc <- if (is.na(sc)) input$ecosim_scen else sc
    m <- tryCatch(withProgress(message = "Reading the model with Rpath", mse_read_model(f, sc)), error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 15); NULL })
    req(m); rv$model <- m; rv$rp <- NULL
    live <- m$rpath$Group[m$rpath$type < 2]
    updateSelectizeInput(session, "stock", choices = live, selected = live[which.max(m$rpath$Biomass[m$rpath$type < 2] > 0)])
    updateSelectizeInput(session, "fleets", choices = m$fleets$fleet)
  })
  observeEvent(input$stock, { m <- rv$model; req(m, length(input$stock)); updateSelectizeInput(session, "fleets", selected = mse_stock_fleets(m, input$stock)) })
  output$model_summary <- renderUI({ m <- rv$model; if (is.null(m)) return(.help("No model loaded."))
    tags$ul(tags$li(tags$b(basename(m$file))), tags$li(sum(m$rpath$type < 3), " groups, ", nrow(m$fleets), " fleets"),
            tags$li("Rpath balance: ", if (m$balanced) tags$span(style = "color:#1b7f3a", "balanced") else tags$span(style = "color:#b00020", "NOT balanced")),
            tags$li("Ecosim scenario: ", m$ecosim_scenario, " (", nrow(m$vulnerability), " vulnerabilities read)")) })
  output$cmp_tab <- DT::renderDT({ m <- rv$model; req(m)
    eb <- NULL; if (!is.null(input$ewe_b)) { x <- fread(input$ewe_b$datapath); names(x) <- tolower(names(x)); if (all(c("group", "b") %in% names(x))) eb <- stats::setNames(x$b, x$group) }
    d <- mse_compare_ecopath(m, eb); num <- intersect(c("TL", "B_rpath", "PB", "QB", "EE_rpath", "B_ewe", "rel_diff"), names(d))
    DT::formatSignif(DT::datatable(d, rownames = FALSE, options = list(pageLength = 25, dom = "tip")), num, 4) })

  ## Rpath against EwE, Ecosim with the same effort
  observeEvent(input$cmp_sim, { m <- rv$model; req(m)
    ok <- mse_ewe_available(); if (!isTRUE(ok)) return(showNotification(paste("EwE:", attr(ok, "message")), type = "error", duration = 15))
    e <- matrix(rep(c(1, 1.5, 0.5), each = 10), 30, nrow(m$fleets), dimnames = list(NULL, m$fleets$fleet))
    rv$cmp_sim <- tryCatch(withProgress(message = "Rpath and EwE runs (EwE takes a little while)",
                                        mse_compare_engines(m, mse_scenario(m, 1:60), e, EWE_RUNS)),
                           error = function(err) { showNotification(conditionMessage(err), type = "error", duration = 20); NULL }) })
  output$cmp_sim_tab <- DT::renderDT({ x <- rv$cmp_sim; req(x)
    d <- x$summary[, .(group, `max |diff| B` = max_rel_diff_B, `diff B, last year` = final_rel_diff_B, `max |diff| catch` = max_rel_diff_C)]
    DT::formatPercentage(DT::datatable(d, rownames = FALSE, options = list(pageLength = 15, dom = "tip")), 2:4, 2) })
  output$cmp_sim_plot <- renderPlot({ x <- rv$cmp_sim; req(x)
    d <- melt(x$table, id.vars = c("year", "group"), measure.vars = c("B_rpath", "B_ewe"), variable.name = "engine", value.name = "B")
    d[, engine := factor(engine, c("B_rpath", "B_ewe"), c("Rpath", "EwE"))]
    ggplot(d, aes(year, B, colour = engine, linetype = engine)) + geom_line(linewidth = 0.9) + facet_wrap(~ group, scales = "free_y") +
      scale_colour_manual(values = c(Rpath = "#2e6b1f", EwE = "#1f4e79")) +
      labs(x = "Year", y = "Biomass (t/km²)", colour = NULL, linetype = NULL, title = "Biomass under the same effort") + wm_theme() + theme(legend.position = "top") })

  ## reference points
  .oms <- reactive({ s <- .vals(input$om_scales); if (!length(s)) s <- 1; stats::setNames(lapply(s, function(v) list(vul_scale = v)), paste0("vul x", s)) })
  observeEvent(input$refpts, { m <- rv$model; req(m, length(input$stock))
    withProgress(message = "Equilibrium runs", { rv$rp <- rbindlist(lapply(names(.oms()), function(o) {
      sc <- mse_scenario(m, 1:60, vul_scale = .oms()[[o]]$vul_scale); r <- mse_reference_points(m, sc, input$stock, input$fleets)
      incProgress(1 / length(.oms())); cbind(om = o, r$table, B0 = r$B0, Fmsy = r$Fmsy) })) }) })
  output$rp_tab <- renderTable({ r <- rv$rp; req(r); unique(r[, .(`operating model` = om, B0 = signif(B0, 3), Fmsy = signif(Fmsy, 3), `Fmsy / Ecopath F` = signif(Fmsy / (F[m == 1][1] %||% NA), 3))]) })
  output$rp_plot <- renderPlot({ r <- rv$rp; req(r)
    ggplot(r, aes(F, C, colour = om)) + geom_line(linewidth = 1) + geom_point(size = 2) +
      labs(title = "Equilibrium catch of the stock against its F", x = "F (per year)", y = "Catch (t/km\u00b2/year)", colour = "Operating model") + wm_theme() })

  ## design size
  output$comp_fleet_ui <- renderUI({ f <- input$fleets; if (!length(f)) return(.help("Choose the fleets in 3 Management."))
    tagList(lapply(seq_along(f), function(i) numericInput(paste0("cf_", i), f[i], 1, min = 0.1, max = 2, step = 0.05, width = "220px"))) })
  .design <- reactive({ list(nom = length(.oms()), nrule = length(input$rules), ncell = length(.vals(input$comp)) * length(.vals(input$iner)), nrep = input$nrep) })
  output$design_size <- renderUI({ d <- .design(); n <- d$nom * d$nrule * d$ncell
    if (identical(input$engine, "ewe")) { k <- d$nrule * d$ncell * d$nrep * (input$nyears + 1) + 12
      return(tags$p(tags$b(d$nrule * d$ncell), " scenarios (", d$nrule, " rules x ", d$ncell, " governance cells) x ", d$nrep, " replicates with EwE: ",
                    tags$b(format(k, big.mark = ",")), " EwE runs; at about 8 s each, ", signif(k * 8 / 3600 / max(1, input$cores %||% 1), 2),
                    " hours with ", input$cores, " runs at a time. Keep it to a few cells and replicates.")) }
    tags$p(tags$b(n), " scenarios (", d$nom, " operating models x ", d$nrule, " rules x ", d$ncell, " governance cells), ", tags$b(format(n * d$nrep, big.mark = ",")),
           " runs of ", input$nyears, " years; about ", signif(n * d$nrep * 0.15 / 60 / max(1, input$cores %||% 1), 2), " minutes on this computer for a model the size of Anchovy Bay (larger models take longer).") })

  ## run in the background
  observeEvent(input$go, { m <- rv$model; req(m, length(input$stock), length(input$rules))
    if (!requireNamespace("callr", quietly = TRUE)) return(showNotification("Install the R package callr.", type = "error"))
    nm <- gsub("[^A-Za-z0-9_-]+", "_", if (nzchar(input$run_name)) input$run_name else "mse")
    d <- file.path(RUNS_DIR, paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", nm)); dir.create(d, recursive = TRUE)
    rules <- list(status_quo = list(type = "status_quo"), ftarget = list(type = "ftarget", F_rel = input$F_rel, Btrigger_rel = input$Btrig),
                  closure = list(type = "closure", hmax = input$hmax, Bclose_rel = input$Bclose), path = list(type = "path", m = .vals(input$path_m)))[input$rules]
    cf <- stats::setNames(vapply(seq_along(input$fleets), function(i) input[[paste0("cf_", i)]] %||% 1, 1), input$fleets)
    args <- list(model_file = m$file, ecosim_scen = input$ecosim_scen, stock = input$stock, fleets = input$fleets, rules = rules, om = .oms(),
                 compliance = .vals(input$comp), inertia = .vals(input$iner), nrep = input$nrep, nyears = input$nyears, burnin = input$burnin,
                 cv = input$cv, rho = input$rho, rec_sd = input$rec_sd, Blim_rel = input$Blim, compliance_by_fleet = if (all(cf == 1)) NULL else cf, cores = input$cores,
                 engine = input$engine %||% "rpath", runs_dir = EWE_RUNS)
    if (identical(args$engine, "ewe")) {
      ok <- mse_ewe_available(); if (!isTRUE(ok)) return(showNotification(paste("EwE engine:", attr(ok, "message")), type = "error", duration = 15))
      args$om <- list(`vul x1` = list(vul_scale = 1)); args$rec_sd <- 0 }
    saveRDS(args, file.path(d, "settings.rds"))
    rv$run_dir <- d
    rv$proc <- callr::r_bg(function(libs, repo, d) {
      options(msewe.repo = repo); for (l in libs) source(l); a <- readRDS(file.path(d, "settings.rds"))
      sc <- suppressWarnings(as.numeric(a$ecosim_scen)); m <- mse_read_model(a$model_file, if (is.na(sc)) a$ecosim_scen else sc)
      D <- mse_design(m, a$stock, a$rules, a$om, a$compliance, a$inertia, a$nrep, a$nyears, a$burnin, a$cv, a$rho, a$rec_sd, a$Blim_rel,
                      fleets = a$fleets, compliance_by_fleet = a$compliance_by_fleet, cores = a$cores, progress_file = file.path(d, "log.txt"),
                      engine = a$engine %||% "rpath", runs_dir = a$runs_dir)
      saveRDS(D, file.path(d, "design.rds")); data.table::fwrite(D$perf, file.path(d, "performance.csv")); data.table::fwrite(D$refpoints, file.path(d, "reference_points.csv"))
      cat("finished\n", file = file.path(d, "log.txt"), append = TRUE)
    }, args = list(file.path(.repo, "MSEwE", c("lib_mse.R", "lib_mse_ewe.R")), .repo, d), stdout = file.path(d, "stdout.txt"), stderr = file.path(d, "stderr.txt"), supervise = FALSE)
    showNotification(paste("Started:", basename(d)), type = "message")
  })
  output$run_status <- renderUI({ invalidateLater(3000); d <- rv$run_dir; if (is.null(d)) return(.help("No run started in this session."))
    alive <- !is.null(rv$proc) && rv$proc$is_alive(); done <- file.exists(file.path(d, "design.rds"))
    tags$p(tags$b(basename(d)), ": ", if (done) tags$span(style = "color:#1b7f3a", "finished") else if (alive) "running" else tags$span(style = "color:#b00020", "stopped (see stderr.txt)")) })
  output$run_log <- renderText({ invalidateLater(3000); d <- rv$run_dir; req(d)
    paste(c(if (file.exists(file.path(d, "log.txt"))) readLines(file.path(d, "log.txt"), warn = FALSE),
            if (file.exists(file.path(d, "stderr.txt"))) utils::tail(readLines(file.path(d, "stderr.txt"), warn = FALSE), 5)), collapse = "\n") })

  ## results
  .runs <- reactive({ input$res_refresh; invalidateLater(15000); r <- list.dirs(RUNS_DIR, recursive = FALSE); r <- r[file.exists(file.path(r, "design.rds"))]; rev(sort(r)) })
  observe({ r <- .runs(); updateSelectInput(session, "res_run", choices = stats::setNames(r, basename(r)), selected = { cur <- isolate(input$res_run); if (length(cur) && nzchar(cur) && cur %in% r) cur else r[1] }) })
  observeEvent(input$res_run, { req(nzchar(input$res_run)); rv$design <- readRDS(file.path(input$res_run, "design.rds")); D <- rv$design
    updateSelectInput(session, "res_om", choices = unique(D$perf$om)); updateSelectInput(session, "tr_rule", choices = unique(D$perf$rule))
    updateSelectInput(session, "tr_comp", choices = sort(unique(D$perf$compliance), decreasing = TRUE)); updateSelectInput(session, "tr_iner", choices = sort(unique(D$perf$inertia))) })
  output$res_refs <- renderTable({ D <- rv$design; req(D); D$refpoints[, .(`operating model` = om, B0 = signif(B0, 3), Fmsy = signif(Fmsy, 3))] })
  output$grid_plot <- renderPlot({ D <- rv$design; req(D, input$res_om); ms <- input$res_measure
    d <- copy(D$perf[om == input$res_om]); d[, value := get(ms)]
    d[, rule := factor(rule, intersect(names(D$settings$rules), unique(rule)))]          # rules in the order they were set
    rng <- range(d$value)
    ggplot(d, aes(factor(inertia), factor(compliance), fill = value)) + geom_tile(colour = "white", linewidth = 0.6) +
      geom_label(aes(label = formatC(value, format = "fg", digits = 2)), size = 3.8, fill = grDevices::adjustcolor("white", 0.75),
                 colour = "black", label.size = 0, label.padding = grid::unit(0.12, "lines")) + facet_wrap(~ rule) +   # readable on any colour scale
      scale_fill_viridis_c(name = MEASURES[[ms]], limits = rng) +
      guides(fill = guide_colourbar(barheight = grid::unit(12, "lines"), barwidth = grid::unit(0.9, "lines"))) +
      labs(title = paste0(MEASURES[[ms]], ", operating model ", input$res_om), x = "Inertia (share of last year's decision kept)", y = "Compliance") +
      wm_theme() + theme(legend.position = "right", panel.grid = element_blank()) })
  .cell <- reactive({ D <- rv$design; req(D, input$tr_rule, input$tr_comp, input$tr_iner, input$res_om)
    D$traj[om == input$res_om & rule == input$tr_rule & abs(compliance - as.numeric(input$tr_comp)) < 1e-9 & abs(inertia - as.numeric(input$tr_iner)) < 1e-9] })
  output$traj_plot <- renderPlot({ x <- .cell(); req(nrow(x)); D <- rv$design
    l <- melt(x, id.vars = c("rep", "year"), measure.vars = c("B_rel", "catch", "m_allowed", "m_actual"))
    s <- l[, .(med = stats::median(value), lo = stats::quantile(value, 0.1), hi = stats::quantile(value, 0.9)), by = .(variable, year)]
    s[, variable := factor(variable, c("B_rel", "catch", "m_allowed", "m_actual"), c("Biomass / B0", "Catch (t/km\u00b2)", "Allowed effort (x Ecopath)", "Actual effort (x Ecopath)"))]
    ggplot(s, aes(year, med)) + geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey80") + geom_line(linewidth = 1) +
      geom_hline(data = data.frame(variable = factor("Biomass / B0", levels(s$variable)), y = D$settings$Blim_rel), aes(yintercept = y), linetype = 2, colour = "#b00020") +
      facet_wrap(~ variable, scales = "free_y") + labs(x = "Year of the simulation", y = NULL) + wm_theme() })
  output$dl_perf <- downloadHandler(function() paste0(basename(input$res_run), "_performance.csv"), function(file) fwrite(rv$design$perf, file, sep = ";", dec = ","))

  ## to Ecospace
  .eff <- reactive({ D <- rv$design; req(D, input$res_om, input$tr_rule)
    e <- mse_effort_path(D, input$res_om, input$tr_rule, as.numeric(input$tr_comp), as.numeric(input$tr_iner))
    e[, .(year, m_allowed = round(m_allowed, 3), m_actual = round(m_actual, 3))] })
  output$eff_tab <- renderTable({ e <- .eff(); req(nrow(e)); rbind(e, data.table(year = NA, m_allowed = round(mean(e$m_allowed), 3), m_actual = round(mean(e$m_actual), 3)))[, year := fifelse(is.na(year), "mean", as.character(year))] })
  ## one replicate of the cell in Rpath, its effort run in EwE
  observeEvent(input$chk_cell, { D <- rv$design; m <- rv$model; req(D, input$res_om, input$tr_rule)
    if (is.null(m) || !identical(normalizePath(m$file), normalizePath(D$settings$model)))
      return(showNotification("Load the design's model in 1 Model first.", type = "warning"))
    vs <- D$settings$om[[input$res_om]]$vul_scale %||% 1
    if (abs(vs - 1) > 1e-9) return(showNotification("EwE runs the model's own vulnerabilities: choose the operating model with vulnerabilities x 1.", type = "warning"))
    ok <- mse_ewe_available(); if (!isTRUE(ok)) return(showNotification(paste("EwE:", attr(ok, "message")), type = "error", duration = 15))
    st <- D$settings; ref <- D$refpoints[om == input$res_om]
    rule <- .mse_abs_rule(st$rules[[input$tr_rule]], list(B0 = ref$B0, Fmsy = ref$Fmsy))
    comp <- stats::setNames(rep(as.numeric(input$tr_comp), length(st$fleets)), st$fleets)
    if (length(st$compliance_by_fleet)) { k <- intersect(names(st$compliance_by_fleet), st$fleets); comp[k] <- pmin(1, comp[k] * st$compliance_by_fleet[k]) }
    sc <- mse_scenario(m, seq_len(max(st$burnin + st$nyears, 60)))
    rv$chk <- tryCatch(withProgress(message = "One replicate in Rpath, then its effort in EwE", {
      r <- mse_run(m, sc, st$stock, rule, nyears = st$nyears, burnin = st$burnin, fleets = st$fleets, cv = st$cv, rho = st$rho,
                   compliance = comp, inertia = as.numeric(input$tr_iner), rec_sd = 0, seed = 1)
      list(run = r, cmp = mse_compare_engines(m, sc, attr(r, "effort"), EWE_RUNS), stock = st$stock, B0 = ref$B0, burnin = st$burnin) }),
      error = function(err) { showNotification(conditionMessage(err), type = "error", duration = 20); NULL }) })
  output$chk_msg <- renderUI({ x <- rv$chk; if (is.null(x)) return(.help("No check run yet."))
    t <- x$cmp$table[group %in% x$stock, .(B_rpath = sum(B_rpath), B_ewe = sum(B_ewe), C_rpath = sum(C_rpath), C_ewe = sum(C_ewe)), by = year]
    tags$p("Stock biomass: largest difference Rpath vs EwE ", tags$b(sprintf("%.1f%%", 100 * max(abs(t$B_rpath / t$B_ewe - 1)))),
           "; catch ", tags$b(sprintf("%.1f%%", 100 * max(abs(t$C_rpath / t$C_ewe - 1)[t$C_ewe > 0], 0))),
           ". Over all groups: largest biomass difference ", tags$b(sprintf("%.1f%%", 100 * max(x$cmp$summary$max_rel_diff_B))), " (", x$cmp$summary$group[1], ").") })
  output$chk_plot <- renderPlot({ x <- rv$chk; req(x)
    t <- x$cmp$table[group %in% x$stock, .(Rpath = sum(B_rpath) / x$B0, EwE = sum(B_ewe) / x$B0), by = year]
    e <- data.table(year = seq_len(nrow(attr(x$run, "effort"))), value = rowMeans(attr(x$run, "effort")))
    d <- rbind(melt(t, id.vars = "year", variable.name = "engine")[, panel := "Stock biomass / B0"],
               e[, .(year, engine = "effort path", value, panel = "Effort of the stock's fleets (x Ecopath)")])
    ggplot(d, aes(year, value, colour = engine, linetype = engine)) + geom_line(linewidth = 1) +
      geom_vline(xintercept = x$burnin + 0.5, colour = "grey60", linetype = 3) + facet_wrap(~ panel, scales = "free_y", ncol = 1) +
      scale_colour_manual(values = c(Rpath = "#2e6b1f", EwE = "#1f4e79", `effort path` = "grey30")) +
      labs(x = "Year (burn-in left of the dotted line)", y = NULL, colour = NULL, linetype = NULL) + wm_theme() + theme(legend.position = "top") })

  output$dl_eff <- downloadHandler(function() paste0("effort_path_", input$tr_rule, "_c", input$tr_comp, "_i", input$tr_iner, ".csv"),
    function(file) { e <- .eff(); fl <- rv$design$settings$fleets
      fwrite(e[, c(list(year = year), stats::setNames(rep(list(m_actual), length(fl)), fl))], file, sep = ";", dec = ",") })
}

shinyApp(ui, server)
