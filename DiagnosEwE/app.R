## EwE tool suite - DiagnosEwE. This file: DiagnosEwE/app.R
## =================================================================
## DiagnosEwE - diagnostics of Ecopath, Ecosim and Ecospace models
## Created by: Daniel Vilas
##
## Checks an EwE model against the rules of good practice and shows what
## to look at before balancing it. Nothing in the model is changed.
##
##   1 Model    the model to check: the EwE files that EwE exports (or that
##              WMed-EwEbuilder writes to <out_dir>/ewe_import/), or the
##              WMed-EwEbuilder workbook
##   2 Groups   one row per group: inputs, what EwE derives from them
##              (trophic level, catch, F, predation, EE, P/Q, R/A) and flags
##   3 PREBAL   biomass, P/B and Q/B across trophic levels, biomass span,
##              P/Q of each group, groups well off the slopes
##   4 Balance  EE of each group, split into predation and catch, and who
##              eats the groups above 1
##   5 Ecosim   fit of a run to the time series: q, SS, skill (MEF,
##              correlation, RI), hold-out years, AIC; observed vs predicted
##   6 Ecospace where the biomass of a run is against observed distributions
##              (maps or survey points): overlap, rank correlation, centre of
##              gravity, residual maps
##   7 Report   the tables and figures in one zip
## Statistics: lib_ecosim_checks.R and lib_ecospace_checks.R (their headers
## give the definitions and references).
##
## Rules: lib_ecopath_checks.R (CHECK_LIMITS), from Heymans et al. 2016,
## Ecological Modelling 331: 173-184, doi:10.1016/j.ecolmodel.2015.12.007.
## Start it from R in the repository folder:  shiny::runApp("DiagnosEwE")
## =================================================================

suppressPackageStartupMessages({ library(shiny); library(data.table); library(ggplot2) })
.app_dir <- getwd()
.repo <- local({ d <- normalizePath(.app_dir); for (i in 1:5) { if (file.exists(file.path(d, "shared", "suite_style.R"))) break; d <- dirname(d) }; d })
source(file.path(.repo, "shared", "suite_style.R"))
source(file.path(.repo, "shared", "figure_style.R"))
renderPlot <- wm_render_plot   # every plot on the page in the shared style (shared/figure_style.R)
source(file.path(.repo, "DiagnosEwE", "lib_ecopath_checks.R"))
source(file.path(.repo, "DiagnosEwE", "lib_ecosim_checks.R"))
source(file.path(.repo, "DiagnosEwE", "lib_ecospace_checks.R"))
out_dir <- tryCatch({ source(file.path(.repo, "WMed-EwEbuilder", "wmed_paths.R")); wmed_set_paths(git_dir = .repo, quiet = TRUE); get("out_dir", envir = .GlobalEnv) },
                    error = function(e) NA_character_)
.def_dir <- if (!is.na(out_dir) && dir.exists(file.path(out_dir, "ewe_import"))) file.path(out_dir, "ewe_import") else ""
## the newest EwERunner run with Ecosim output, and with Ecospace maps
.newest <- function(pat) { if (is.na(out_dir)) return(""); f <- list.files(file.path(out_dir, "ewe_runs"), pat, recursive = TRUE, full.names = TRUE)
  if (!length(f)) "" else dirname(f[which.max(file.mtime(f))]) }
.def_sim <- .newest("^Biomass_annual\\.csv$")
.def_asc <- .newest("^EcospaceMapBiomass-.*\\.asc$")
.def_wb <- if (!is.na(out_dir) && file.exists(file.path(out_dir, "ecopath_ecosim_inputs.xlsx"))) file.path(out_dir, "ecopath_ecosim_inputs.xlsx") else ""

.card <- function(title, ..., step = NULL, icon = NULL) suite_card(title, ..., step = step, icon = icon)
.help <- function(...) tags$div(class = "text-muted small mb-2", ...)
TYPE_COL <- c(consumer = "#0072B2", producer = "#009E73", detritus = "#6B6B6B")
SEV_COL <- c(ok = "#9aa5ae", warn = "#E69F00", error = "#D55E00")

.nav_style <- if (exists("navbar_options", asNamespace("bslib"))) list(navbar_options = bslib::navbar_options(bg = SUITE_PALETTE$diagnosewe[["dark"]], theme = "dark")) else
  list(bg = SUITE_PALETTE$diagnosewe[["dark"]], inverse = TRUE)
ui <- do.call(bslib::page_navbar, c(.nav_style, list(
  title = suite_brand("diagnosewe"), window_title = "DiagnosEwE", id = "nav", fillable = FALSE,
  theme = suite_theme("diagnosewe"),
  header = tagList(suite_page_parts("diagnosewe", .repo, "Diagnostics of Ecopath, Ecosim and Ecospace models"),
                   tags$style(HTML(".table{font-size:.82rem} .dg-num{font-size:1.6rem;font-weight:600} .dg-box{border:1px solid #e3d5c4;border-radius:8px;padding:8px 14px;margin-bottom:8px} td.dg-wrap{white-space:normal;min-width:260px;font-size:.78rem;line-height:1.25}"))),
  bslib::nav_panel(suite_tab("1", "Model"), value = "1 Model",
    bslib::layout_columns(col_widths = c(6, 6),
      .card("Model to check", step = "1", icon = "\U0001f41f",
        .help("EwE files: in EwE, File > Export model to CSV (or the ewe_import folder that WMed-EwEbuilder writes). The folder must hold *-Basic_input.csv and *-Diet_composition.csv; *-Landings.csv and *-Discards.csv add the catch."),
        radioButtons("src", NULL, c("EwE files (folder)" = "csv", "WMed-EwEbuilder workbook (.xlsx)" = "wb"), inline = TRUE),
        conditionalPanel("input.src == 'csv'", textInput("csv_dir", "Folder", value = .def_dir, width = "100%", placeholder = "/path/to/folder with the EwE csv files")),
        conditionalPanel("input.src == 'wb'", textInput("wb_path", "Workbook", value = .def_wb, width = "100%", placeholder = "/path/to/ecopath_ecosim_inputs.xlsx")),
        actionButton("load", "Check the model", class = "btn-primary btn-sm")),
      .card("Summary", step = "1", icon = "\U0001f50e", uiOutput("summary")))),
  bslib::nav_panel(suite_tab("2", "Groups"), value = "2 Groups",
    .card("Groups", step = "2", icon = "\U0001f9fe",
      .help("Sorted worst first. Red: EwE cannot balance the group as it is (EE above 1, catch above production, P/Q above 0.5, no respiration left, missing values, empty diet). ",
            "Yellow: unusual (P/Q outside 0.1-0.3, cannibalism above 5%). TL = trophic level from the diet; EE = (predation + catch) / production, ",
            "EE_pred and EE_fish its two parts; EE_cause why EE is above 1 (predation, catch or both), what_to_check where to look; RA = respiration / assimilation; RB = respiration / biomass. Limits: CHECK_LIMITS in DiagnosEwE/lib_ecopath_checks.R."),
      checkboxInput("flagged", "Only groups with a flag", TRUE),
      DT::DTOutput("groups"))),
  bslib::nav_panel(suite_tab("3", "PREBAL"), value = "3 PREBAL",
    bslib::layout_columns(col_widths = c(7, 5),
      .card("Across trophic levels", step = "3", icon = "\U0001f4c9",
        .help("Pre-balance diagnostics (PREBAL): biomass, and the rates of predators, should fall with trophic level; biomass should span about 5 to 7 orders of magnitude. ",
              "Line: least-squares fit of log10(value) on trophic level, band its 95% confidence interval. Labelled: groups whose standardised residual is beyond 2 (to check, not wrong by themselves). Mammals and birds have high Q/B by nature."),
        selectInput("pb_var", NULL, c("Biomass (t/km2)" = "B", "P/B (/year)" = "PB", "Q/B (/year)" = "QB"), width = "220px"),
        plotOutput("prebal_plot", height = "520px")),
      .card("Slopes and span", step = "3", icon = "\U0001f4cf", tableOutput("prebal_tab"), uiOutput("span"), tableOutput("off_tab"))),
    .card("P/Q of each group", step = "3", icon = "\u2696\ufe0f",
      .help("Gross efficiency P/Q: mostly 0.1-0.3 (shaded), above 0.5 rare. Mammals and birds are much lower by nature."),
      plotOutput("pq_plot", height = "auto"))),
  bslib::nav_panel(suite_tab("4", "Balance"), value = "4 Balance",
    .card("Ecotrophic efficiency", step = "4", icon = "\u2696\ufe0f",
      .help("EE of each group with a biomass and a P/B; colour and shape: whether predation (from the diet matrix) or catch is the larger part. Above 1 (dashed line) the group cannot balance: lower predation on it (diet), its catch, or raise its biomass or P/B, whichever is least certain."),
      plotOutput("ee_plot", height = "auto")),
    .card("Who eats the groups with EE above 1", step = "4", icon = "\U0001f988", tableOutput("pred_tab"))),
  bslib::nav_panel(suite_tab("5", "Ecosim"), value = "5 Ecosim",
    bslib::layout_columns(col_widths = c(6, 6),
      .card("Run and observations", step = "5", icon = "\U0001f4c8",
        .help("The Ecosim output of a run (folder with Biomass_annual.csv and Catch_annual.csv, as EwE and EwERunner write them) and the time series it should reproduce (an EwE time-series csv, or the WMed-EwEbuilder workbook, sheet Ecosim_ts). Series are matched to groups by their Target number."),
        textInput("sim_dir", "Ecosim output folder", value = .def_sim, width = "100%"),
        textInput("sim_obs", "Observed time series (.csv or workbook .xlsx)", value = .def_wb, width = "100%"),
        fluidRow(column(6, numericInput("sim_hold", "Hold out the years from (empty = none)", value = NA, step = 1, width = "100%")),
                 column(6, numericInput("sim_k", "Parameters estimated (for AIC)", value = 0, min = 0, step = 1, width = "100%"))),
        actionButton("sim_go", "Compare", class = "btn-primary btn-sm")),
      .card("Summary", step = "5", icon = "\U0001f50e", uiOutput("sim_summary"))),
    .card("Fit of each series", step = "5", icon = "\U0001f9fe",
      .help("q: scaling of the prediction (fitted for relative series, 1 for absolute series and catches). SS: sum of squared log residuals (EwE's measure); wSS = weight x SS. MEF: modelling efficiency (1 perfect, 0 = as good as the mean of the observations, below 0 worse). r_log: correlation in log. RI: average factor between observed and predicted. bias: mean log residual (> 0 model too low). Skill: good MEF >= 0.5, fair 0-0.5, poor < 0. With hold-out years, *_holdout are those years predicted with the q of the years before."),
      DT::DTOutput("sim_table")),
    .card("Observed and predicted", step = "5", icon = "\U0001f4c9",
      .help("Points: observations; line: the run (times q). Shaded: hold-out years. Series sorted by weighted SS, worst first; pick others below."),
      selectizeInput("sim_pick", NULL, choices = NULL, multiple = TRUE, width = "100%"),
      plotOutput("sim_plot", height = "auto"))),
  bslib::nav_panel(suite_tab("6", "Ecospace"), value = "6 Ecospace",
    bslib::layout_columns(col_widths = c(6, 6),
      .card("Run and observed distributions", step = "6", icon = "\U0001f5fa\ufe0f",
        .help("The biomass maps of an Ecospace run (folder with EcospaceMapBiomass-<group>-<step>.asc) and where the groups are observed: a folder of .asc maps on the run's grid named by group, or a csv of points with columns lon, lat, group, value (survey densities: averaged by cell). Groups are matched by name; only the pattern is compared, not the totals."),
        textInput("esp_dir", "Ecospace maps folder", value = .def_asc, width = "100%"),
        textInput("esp_obs", "Observed (folder of .asc or .csv of points)", value = "", width = "100%"),
        numericInput("esp_last", "Average the maps of the last ... time steps (months)", value = 12, min = 1, step = 1, width = "60%"),
        actionButton("esp_go", "Compare", class = "btn-primary btn-sm")),
      .card("Summary", step = "6", icon = "\U0001f50e", uiOutput("esp_summary"))),
    bslib::layout_columns(col_widths = c(6, 6),
      .card("Time series: the run against observed series", step = "6", icon = "\U0001f4c8",
        .help("The run as time series (each month's map averaged over the water cells, weighted by cell area, then by year: t/km2 of the mapped area), compared with observed biomass and catch series as in 5 Ecosim: q, SS, MEF per series. It reads EcospaceMapBiomass-<group>.csv and EcospaceMapCatch-<group>.csv from the maps folder above or its parent (EwE writes them in <scenario>/csv/). Series are matched to groups by name, and by number through the Ecopath groups of tab 1 when a model is loaded. Observations of only part of the area do not compare directly."),
        textInput("espts_obs", "Observed time series (.csv or workbook .xlsx)", value = .def_wb, width = "100%"),
        numericInput("espts_hold", "Hold out the years from (empty = none)", value = NA, step = 1, width = "60%"),
        actionButton("espts_go", "Compare the time series", class = "btn-primary btn-sm")),
      .card("Time series summary", step = "6", icon = "\U0001f50e", uiOutput("espts_summary"))),
    .card("Fit of each series (Ecospace)", step = "6", icon = "\U0001f9fe",
      .help("Same statistics as 5 Ecosim. Skill: good MEF >= 0.5, fair 0-0.5, poor < 0."),
      DT::DTOutput("espts_table")),
    .card("Observed and predicted (Ecospace)", step = "6", icon = "\U0001f4c9",
      .help("Points: observations; line: the Ecospace run (mean of the map, times q). Series sorted by weighted SS, worst first; pick others below."),
      selectizeInput("espts_pick", NULL, choices = NULL, multiple = TRUE, width = "100%"),
      plotOutput("espts_plot", height = "auto")),
    .card("Fit of each group", step = "6", icon = "\U0001f9fe",
      .help("D: Schoener's overlap of the two distributions (1 same, 0 none). rho: rank correlation of the cells. MEF: modelling efficiency of the cell shares. cog_km: distance between the centres of gravity. top_hit: share of the observed hotspot cells (top 10%) that the run also puts in its top 10%."),
      DT::DTOutput("esp_table")),
    .card("Maps", step = "6", icon = "\U0001f30d",
      selectInput("esp_pick", NULL, choices = NULL, width = "300px"),
      .help("Share of the group's biomass in each cell: observed, predicted, and predicted minus observed (red: the run puts too much there)."),
      plotOutput("esp_plot", height = "auto"))),
  bslib::nav_panel(suite_tab("7", "Report"), value = "7 Report",
    .card("Report", step = "7", icon = "\U0001f4e6",
      .help("All tables (csv: ';' columns, ',' decimals) and figures (png) of the checks run in this session (Ecopath, Ecosim, Ecospace), with a README giving the inputs, the date and the rules used."),
      downloadButton("dl", "Download the report (.zip)", class = "btn-primary btn-sm")))
)))

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
server <- function(input, output, session) {
  ## Opened from EwERunner (Results > Check this run in DiagnosEwE): the
  ## address carries the run's folders, e.g. ?sim=<folder>&obs=<file>&esp=<folder>&tab=ecosim
  observeEvent(session$clientData$url_search, {
    q <- shiny::parseQueryString(session$clientData$url_search %||% "")
    if (nzchar(q$sim %||% "")) updateTextInput(session, "sim_dir", value = q$sim)
    if (nzchar(q$obs %||% "")) { updateTextInput(session, "sim_obs", value = q$obs); updateTextInput(session, "espts_obs", value = q$obs) }
    if (nzchar(q$esp %||% "")) updateTextInput(session, "esp_dir", value = q$esp)
    tab <- switch(q$tab %||% "", ecosim = "5 Ecosim", ecospace = "6 Ecospace", NULL)
    if (!is.null(tab)) bslib::nav_select("nav", tab, session = session)
  }, once = TRUE)
  rv <- reactiveValues(x = NULL, ch = NULL, pb = NULL, err = NULL)
  ## the model is checked by itself on start when the default folder holds one; Check does it again
  .load_model <- function() {
    rv$err <- NULL
    x <- tryCatch(if (input$src == "csv") ecopath_read_ewe_csv(trimws(input$csv_dir)) else ecopath_read_inputs(trimws(input$wb_path)),
                  error = function(e) { rv$err <- conditionMessage(e); NULL })
    if (is.null(x)) { if (is.null(rv$err)) rv$err <- "The model could not be read."; return() }
    rv$x <- x; rv$ch <- ecopath_input_checks(x); rv$pb <- ecopath_prebal(x, rv$ch)
  }
  observeEvent(input$load, .load_model())
  observeEvent(input$csv_dir, if (nzchar(.def_dir) && identical(input$csv_dir, .def_dir)) .load_model(), once = TRUE)
  output$summary <- renderUI({
    if (!is.null(rv$err)) return(tags$div(class = "text-danger", rv$err))
    ch <- rv$ch; if (is.null(ch)) return(.help("Choose the model and press Check."))
    box <- function(n, lab, col) tags$div(class = "dg-box", tags$span(class = "dg-num", style = paste0("color:", col), n), " ", lab)
    tagList(tags$p(rv$x$source),
      box(sum(ch$severity == "error"), "groups EwE cannot balance as they are", SEV_COL[["error"]]),
      box(sum(ch$severity == "warn"), "groups with unusual values", SEV_COL[["warn"]]),
      box(sprintf("%d of %d", sum(ch$EE > 1, na.rm = TRUE), sum(is.finite(ch$EE))),
          { cs <- sub(":.*", "", ch$EE_cause[!is.na(ch$EE_cause)])
            sprintf("groups with EE above 1: %d from predation, %d from catch, %d from both (column EE_cause)", sum(cs == "predation"), sum(cs == "catch"), sum(cs == "both")) },
          SEV_COL[["error"]]),
      box(sprintf("%.1f", rv$pb$span$orders_of_magnitude), paste0("orders of magnitude of biomass (expected 5-7): ", rv$pb$span$flag), "#7a3e0c"),
      .help("Next: 2 Groups for the flags of each group, 3 PREBAL for the trophic structure, 4 Balance for EE."))
  })
  output$groups <- DT::renderDT({
    ch <- rv$ch; req(ch); if (isTRUE(input$flagged)) ch <- ch[severity != "ok"]
    ch <- ch[order(match(severity, c("error", "warn", "ok")), -fifelse(is.finite(EE), EE, -1))]   # worst first
    lead <- c("num", "name", "severity", "EE", "EE_cause", "what_to_check", "EE_pred", "EE_fish", "flags", "TL", "B", "PB", "QB", "PQ")
    ch <- ch[, c(intersect(lead, names(ch)), setdiff(names(ch), lead)), with = FALSE]
    num <- c("TL", "B", "PB", "QB", "PQ", "EE_input", "U", "landings", "discards", "catch", "F", "M2", "EE", "EE_pred", "EE_fish", "RA", "RB", "diet_sum", "cannibalism")
    txt <- match(intersect(c("flags", "main_predators", "EE_cause", "what_to_check"), names(ch)), names(ch)) - 1L
    DT::datatable(ch, rownames = FALSE, class = "compact hover", filter = "none",
                  options = list(pageLength = 25, scrollX = TRUE, autoWidth = FALSE, dom = "ftip",
                                 columnDefs = list(list(targets = txt, width = "320px", className = "dg-wrap"),
                                                   list(targets = setdiff(seq_along(ch) - 1L, txt), className = "dt-nowrap")))) |>
      DT::formatSignif(num, 3) |>
      DT::formatStyle("severity", target = "row", backgroundColor = DT::styleEqual(c("error", "warn"), c("#fbd5d2", "#ffefc7"))) |>
      DT::formatStyle("severity", fontWeight = "bold", color = DT::styleEqual(c("error", "warn"), c("#9b1c12", "#7a5200")))
  })
  ## PREBAL figure: one variable against trophic level
  .prebal_fig <- function(v) {
    d <- rv$pb$data; req(d)
    lab <- c(B = "Biomass (t/km2)", PB = "P/B (/year)", QB = "Q/B (/year)")[[v]]
    d <- d[is.finite(get(v)) & get(v) > 0]; if (v == "QB") d <- d[type == "consumer"]
    d[, y := get(v)]
    off <- rv$pb$off_slope[variable == lab]
    ggplot(d, aes(TL, y)) +
      geom_smooth(method = "lm", formula = y ~ x, colour = "black", fill = "grey85", linewidth = 0.6) +
      geom_point(aes(colour = type, shape = type), size = 2.2) +
      (if (requireNamespace("ggrepel", quietly = TRUE))
         ggrepel::geom_text_repel(data = d[num %in% off$num], aes(label = name), size = 3.4, colour = "black", min.segment.length = 0, seed = 1, box.padding = 0.4)
       else geom_text(data = d[num %in% off$num], aes(label = name), size = 3.4, hjust = -0.08, colour = "black")) +
      scale_x_continuous(expand = expansion(mult = c(0.03, 0.12))) +
      scale_y_log10(labels = scales::label_number(drop0trailing = TRUE, big.mark = "")) +
      scale_colour_manual(values = TYPE_COL, name = NULL) + scale_shape_manual(values = c(consumer = 16, producer = 17, detritus = 15), name = NULL) +
      labs(x = "Trophic level", y = paste(lab, "(log scale)"), title = sprintf("%s across trophic levels (n = %d groups)", lab, nrow(d))) +
      wm_theme(base_size = 13, grid = "y")
  }
  output$prebal_plot <- renderPlot(.prebal_fig(input$pb_var), res = 110)
  output$prebal_tab <- renderTable({ s <- rv$pb$summary; req(s)
    s[, .(Variable = variable, n, `Slope (log10 per TL)` = round(slope_log10_per_TL, 3), `95% CI` = sprintf("%.3f to %.3f", slope_lo95, slope_hi95),
          `Change per TL` = sprintf("%+.0f%%", change_per_TL_pct), R2 = round(r2, 2))] })
  output$span <- renderUI({ s <- rv$pb$span; req(s); tags$p(sprintf("Biomass span: %.1f orders of magnitude (expected %s): %s.", s$orders_of_magnitude, s$expected, s$flag)) })
  output$off_tab <- renderTable({ o <- rv$pb$off_slope; req(o); if (!nrow(o)) return(NULL)
    o[, .(Group = name, Variable = variable, TL = sprintf("%.2f", TL), Value = vapply(value, function(v) format(signif(v, 3), scientific = FALSE, drop0trailing = TRUE), ""), Where = direction)] })
  .pq_fig <- function() {
    ch <- rv$ch; req(ch); d <- ch[type == "consumer" & is.finite(PQ)]
    d[, name := factor(name, levels = name[order(PQ)])]
    endo <- grepl(CHECK_LIMITS$endotherm, d$name, ignore.case = TRUE)
    d[, status := fifelse(PQ > CHECK_LIMITS$pq_error, "above 0.5 (rare)",
                  fifelse(endo, "mammal or bird (low by nature)",
                  fifelse(PQ < CHECK_LIMITS$pq_min | PQ > CHECK_LIMITS$pq_max, "outside 0.1-0.3", "within 0.1-0.3")))]
    st <- c("within 0.1-0.3" = "#9aa5ae", "outside 0.1-0.3" = "#E69F00", "above 0.5 (rare)" = "#D55E00", "mammal or bird (low by nature)" = "#0072B2")
    sh <- c("within 0.1-0.3" = 16, "outside 0.1-0.3" = 17, "above 0.5 (rare)" = 15, "mammal or bird (low by nature)" = 1)
    ggplot(d, aes(PQ, name)) + annotate("rect", xmin = 0.1, xmax = 0.3, ymin = -Inf, ymax = Inf, fill = "#fbe7cf") +
      geom_vline(xintercept = 0.5, linetype = "dashed", colour = "#6B6B6B") +
      geom_point(aes(colour = status, shape = status), size = 2.4) +
      scale_colour_manual(values = st, name = NULL) + scale_shape_manual(values = sh, name = NULL) +
      guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2)) +
      scale_x_continuous(limits = c(0, max(0.55, max(d$PQ) * 1.05)), expand = expansion(mult = c(0, 0.02))) +
      labs(x = "P/Q (production / consumption)", y = NULL,
           title = sprintf("Gross efficiency of %d consumer groups: %d outside 0.1-0.3", nrow(d), sum(d$status %in% c("outside 0.1-0.3", "above 0.5 (rare)")))) +
      wm_theme(base_size = 12, grid = "x")
  }
  output$pq_plot <- renderPlot(.pq_fig(), res = 110, height = function() { ch <- rv$ch; if (is.null(ch)) 300 else 160 + 19 * sum(ch$type == "consumer" & is.finite(ch$PQ)) })
  .ee_fig <- function() {
    ch <- rv$ch; req(ch); d <- ch[is.finite(EE)]
    floor_v <- 0.001
    d[, `:=`(x = pmax(EE, floor_v), cause = fifelse(EE <= 0, "EE = 0 (not eaten, not fished)",
                                           fifelse(EE_fish >= EE_pred, "mostly catch", "mostly predation")))]
    d[, name := factor(name, levels = name[order(EE)])]
    cc <- c("mostly predation" = "#0072B2", "mostly catch" = "#E69F00", "EE = 0 (not eaten, not fished)" = "#9aa5ae")
    sh <- c("mostly predation" = 16, "mostly catch" = 17, "EE = 0 (not eaten, not fished)" = 1)
    ggplot(d, aes(x, name)) + geom_vline(xintercept = 1, linetype = "dashed") +
      geom_segment(aes(x = floor_v, xend = x, yend = name), colour = "grey85", linewidth = 0.4) +
      geom_point(aes(colour = cause, shape = cause), size = 2.4) +
      scale_x_log10(breaks = c(floor_v, 0.01, 0.1, 1, 10, 100), labels = c("\u2264 0.001", "0.01", "0.1", "1", "10", "100")) +
      scale_colour_manual(values = cc, name = NULL) + scale_shape_manual(values = sh, name = NULL) +
      labs(x = "EE = (predation + catch) / production (log scale; 0 and values below 0.001 at the left edge)", y = NULL,
           title = sprintf("EE of %d groups: %d above 1 (dashed line)", nrow(d), sum(d$EE > 1))) +
      wm_theme(base_size = 12, grid = "x")
  }
  output$ee_plot <- renderPlot(.ee_fig(), res = 110, height = function() { ch <- rv$ch; if (is.null(ch)) 300 else 160 + 19 * sum(is.finite(ch$EE)) })
  output$pred_tab <- renderTable({ ch <- rv$ch; req(ch); p <- ch[!is.na(main_predators)][order(-EE)]
    if (!nrow(p)) return(NULL); p[, .(Group = name, EE = vapply(EE, function(v) format(signif(v, 3), drop0trailing = TRUE), ""), `Main predators (share of predation)` = main_predators)] })
  ## ---- Ecosim ---------------------------------------------------------------
  sv <- reactiveValues(obs = NULL, pred = NULL, fit = NULL, aic = NULL, err = NULL, hold = NULL)
  observeEvent(input$sim_go, {
    sv$err <- NULL
    if (!nzchar(trimws(input$sim_obs %||% "")) || !file.exists(trimws(input$sim_obs))) {
      sv$err <- paste("No observed time series to compare with. Give a time-series file (EwE's time-series CSV, or the builder workbook with its Ecosim_ts sheet) in 'Observed time series'.",
                      "A run opened from EwERunner brings its own (timeseries_used.csv) only when it was run with a time-series dataset.")
      return()
    }
    if (!dir.exists(trimws(input$sim_dir %||% ""))) { sv$err <- "The Ecosim output folder does not exist: choose the run's output folder (out)."; return() }
    r <- tryCatch({
      o <- ecosim_read_obs(trimws(input$sim_obs)); p <- ecosim_read_pred(trimws(input$sim_dir))
      h <- if (is.finite(input$sim_hold)) as.integer(input$sim_hold) else NULL
      f <- ecosim_fit(o, p, holdout_from = h); list(o = o, p = p, f = f, h = h, hd = ecosim_run_header(trimws(input$sim_dir)))
    }, error = function(e) { sv$err <- conditionMessage(e); NULL })
    if (is.null(r)) return()
    sv$obs <- r$o; sv$pred <- r$p; sv$fit <- r$f; sv$hold <- r$h; sv$hd <- r$hd
    sv$aic <- if (isTRUE(input$sim_k > 0)) ecosim_aic(r$f, input$sim_k) else NULL
    fitted <- r$f[n >= 2][order(-wSS)]
    updateSelectizeInput(session, "sim_pick", choices = stats::setNames(fitted$series, fitted$name), selected = utils::head(fitted$series, 12))
  })
  output$sim_summary <- renderUI({
    if (!is.null(sv$err)) return(tags$div(class = "text-danger", sv$err))
    f <- sv$fit; if (is.null(f)) return(.help("Choose the run and the observations and press Compare."))
    ff <- f[n >= 2]; box <- function(n, lab, col = "#7a3e0c") tags$div(class = "dg-box", tags$span(class = "dg-num", style = paste0("color:", col), n), " ", lab)
    hd <- sv$hd %||% list(); y0 <- suppressWarnings(min(sv$obs$year[sv$obs$kind %in% c("biomass", "catch")], na.rm = TRUE))
    warn_ts <- if (identical(hd$time_series, "-")) "This run loaded no time series in EwE (its header says TimeSeries: -): EwE did not force it with the series' effort or catches, so the fit below is not the one EwE reports. Run it again with the time-series dataset selected."
               else if (is.finite(hd$start_year %||% NA) && is.finite(y0) && hd$start_year != y0) sprintf("The run starts in %d but the observations in %d: check that the run used this time-series dataset (run: %s).", hd$start_year, y0, hd$time_series %||% "?")
    tagList(
      if (!is.null(warn_ts)) tags$div(class = "alert alert-warning py-2 small", warn_ts),
      if (!is.null(hd$time_series)) .help(sprintf("Run: Ecosim scenario %s, time series %s, from %s (EwE %s).", hd$scenario %||% "?", hd$time_series %||% "?", hd$start_year %||% "?", hd$ewe %||% "?")),
      box(nrow(ff), sprintf("series compared (%d observations); %d not fitted: drivers or no match", sum(ff$n), nrow(f) - nrow(ff))),
      box(sum(ff$skill == "good"), "with good skill (MEF \u2265 0.5)", "#009E73"),
      box(sum(ff$skill == "fair"), "fair (MEF 0\u20130.5)", SEV_COL[["warn"]]),
      box(sum(ff$skill == "poor"), "poor (MEF < 0: worse than the mean of the observations)", SEV_COL[["error"]]),
      box(sprintf("%.3g", sum(ff$wSS)), "weighted SS"),
      if (!is.null(sv$aic)) box(sprintf("%.1f", sv$aic$AICc), sprintf("AICc (AIC %.1f, k = %d)", sv$aic$AIC, sv$aic$k)) else .help("Give the number of parameters estimated (vulnerabilities searched + anomaly spline points) to get AIC and AICc."))
  })
  output$sim_table <- DT::renderDT({
    f <- sv$fit; req(f)
    keep <- intersect(c("name", "kind", "group", "weight", "n", "years", "q", "SS", "wSS", "r_log", "MEF", "RMSE", "RI", "bias", "skill",
                        "n_fit", "MEF_fit", "n_holdout", "MEF_holdout", "RMSE_holdout", "bias_holdout", "note"), names(f))
    f <- f[order(-fifelse(is.finite(wSS), wSS, -Inf)), keep, with = FALSE]
    DT::datatable(f, rownames = FALSE, class = "compact hover", options = list(pageLength = 25, dom = "ftip", scrollX = TRUE)) |>
      DT::formatSignif(intersect(c("q", "SS", "wSS", "r_log", "MEF", "RMSE", "RI", "bias", "MEF_fit", "MEF_holdout", "RMSE_holdout", "bias_holdout"), keep), 3) |>
      DT::formatStyle("skill", target = "row", backgroundColor = DT::styleEqual(c("poor", "fair"), c("#fbd5d2", "#ffefc7")))
  })
  .sim_fig <- function(pick = input$sim_pick, st = sv, what = "Observed (points) and predicted (line, times q)") {
    req(st$fit, length(pick)); d <- ecosim_fit_table(st$obs, st$pred, st$fit)[series %in% pick]
    req(nrow(d) > 0)                                           # a pick that is not (yet) in this fit
    d[, lab := factor(paste0(name, "  (", skill, ")"), levels = unique(paste0(name, "  (", skill, ")"))[order(match(unique(series), pick))])]
    p <- ggplot(d, aes(year))
    if (!is.null(st$hold)) p <- p + annotate("rect", xmin = st$hold - 0.5, xmax = Inf, ymin = -Inf, ymax = Inf, fill = "grey92")
    p + geom_line(aes(y = predicted), colour = "#0072B2", linewidth = 0.8, na.rm = TRUE) +
      geom_point(aes(y = observed), colour = "black", size = 1.6, na.rm = TRUE) +
      facet_wrap(~lab, scales = "free_y", ncol = 3) + labs(x = NULL, y = NULL, title = what) +
      wm_theme(base_size = 12, grid = "y") + theme(strip.text = element_text(hjust = 0))
  }
  output$sim_plot <- renderPlot(.sim_fig(), res = 110, height = function() 120 + 230 * ceiling(max(1, length(input$sim_pick)) / 3))

  ## ---- Ecospace -------------------------------------------------------------
  ev <- reactiveValues(pred = NULL, obs = NULL, fit = NULL, err = NULL)
  observeEvent(input$esp_go, {
    ev$err <- NULL
    r <- tryCatch({
      p <- ecospace_read_pred(trimws(input$esp_dir), n_last = max(1, input$esp_last))
      o <- ecospace_read_obs(trimws(input$esp_obs), p[[1]]); list(p = p, o = o, f = ecospace_fit(p, o))
    }, error = function(e) { ev$err <- conditionMessage(e); NULL })
    if (is.null(r)) return()
    ev$pred <- r$p; ev$obs <- r$o; ev$fit <- r$f
    g <- r$f[n_cells >= 5][order(D)]$group
    updateSelectInput(session, "esp_pick", choices = g, selected = g[1])
  })
  output$esp_summary <- renderUI({
    if (!is.null(ev$err)) return(tags$div(class = "text-danger", ev$err))
    f <- ev$fit; if (is.null(f)) return(.help("Choose the run's maps and the observed distributions and press Compare."))
    ff <- f[n_cells >= 5]; box <- function(n, lab, col = "#7a3e0c") tags$div(class = "dg-box", tags$span(class = "dg-num", style = paste0("color:", col), n), " ", lab)
    tagList(box(nrow(ff), sprintf("groups compared (of %d in the run, %d observed)", length(ev$pred), length(ev$obs))),
            box(sprintf("%.2f", stats::median(ff$D)), "median overlap D (1 = same distribution)"),
            box(sum(ff$D < 0.5), "groups with D below 0.5", SEV_COL[["error"]]),
            .help(sprintf("Maps averaged over time steps %s.", paste(range(attr(ev$pred, "steps")), collapse = "-"))))
  })
  output$esp_table <- DT::renderDT({ f <- ev$fit; req(f)
    DT::datatable(f[order(D)], rownames = FALSE, class = "compact hover", options = list(pageLength = 25, dom = "ftip")) |>
      DT::formatSignif(intersect(c("rho", "D", "MEF", "cog_km", "top_hit"), names(f)), 3) })
  .esp_fig <- function(g = input$esp_pick) {
    req(ev$fit, g); key <- function(x) gsub("[^a-z0-9]", "", tolower(x))
    p <- ev$pred[[g]]; o <- ev$obs[[names(ev$obs)[key(names(ev$obs)) == key(g)][1]]]
    sh <- function(r) { v <- terra::values(r, mat = FALSE); v / sum(v, na.rm = TRUE) }
    i <- is.finite(terra::values(p, mat = FALSE)) & is.finite(terra::values(o, mat = FALSE)); xy <- terra::xyFromCell(p, which(i))
    d <- rbind(data.table(x = xy[, 1], y = xy[, 2], v = sh(o)[i] / sum(sh(o)[i]), panel = "Observed"),
               data.table(x = xy[, 1], y = xy[, 2], v = sh(p)[i] / sum(sh(p)[i]), panel = "Predicted"))
    res <- data.table(x = xy[, 1], y = xy[, 2], v = d[panel == "Predicted", v] - d[panel == "Observed", v])
    lim <- max(abs(res$v)); ar <- diff(range(xy[, 2])) / max(diff(range(xy[, 1])), 1e-9)
    m1 <- ggplot(d, aes(x, y, fill = v)) + geom_raster() + facet_wrap(~panel) + coord_equal(expand = FALSE) +
      scale_fill_viridis_c(name = "Share of\nbiomass") + labs(x = NULL, y = NULL, title = g) + wm_theme_map(12)
    m2 <- ggplot(res, aes(x, y, fill = v)) + geom_raster() + coord_equal(expand = FALSE) +
      scale_fill_gradientn(colours = grDevices::hcl.colors(101, "Blue-Red 3"), limits = c(-lim, lim), name = "Predicted -\nobserved") +
      labs(x = NULL, y = NULL, title = "Residual") + wm_theme_map(12)
    patchwork::wrap_plots(m1, m2, widths = c(2, 1))
  }
  output$esp_plot <- renderPlot(.esp_fig(), res = 110, height = function() { p <- ev$pred; if (is.null(p)) 300 else {
    r <- p[[1]]; max(320, 1000 / 3 * terra::nrow(r) / terra::ncol(r) + 140) } })

  ## ---- Ecospace as time series ------------------------------------------------
  tv <- reactiveValues(obs = NULL, pred = NULL, fit = NULL, err = NULL, hold = NULL)
  observeEvent(input$espts_go, {
    tv$err <- NULL
    ob <- trimws(input$espts_obs %||% "")
    if (!nzchar(ob) || !file.exists(ob)) { tv$err <- "No observed time series: give EwE's time-series csv or the builder workbook (sheet Ecosim_ts)."; return() }
    r <- tryCatch({
      o <- ecosim_read_obs(ob)
      p <- ecospace_read_ts(trimws(input$esp_dir), o, groups = if (!is.null(rv$x)) rv$x$groups[, .(num, name)] else NULL)
      h <- if (is.finite(input$espts_hold)) as.integer(input$espts_hold) else NULL
      list(o = o, p = p[!is.na(group)], f = ecosim_fit(o, p[!is.na(group)], holdout_from = h), h = h, unmatched = unique(p[is.na(group), name]))
    }, error = function(e) { tv$err <- conditionMessage(e); NULL })
    if (is.null(r)) return()
    tv$obs <- r$o; tv$pred <- r$p; tv$fit <- r$f; tv$hold <- r$h; tv$unmatched <- r$unmatched
    fitted <- r$f[n >= 2][order(-wSS)]
    updateSelectizeInput(session, "espts_pick", choices = stats::setNames(fitted$series, fitted$name), selected = utils::head(fitted$series, 12))
  })
  output$espts_summary <- renderUI({
    if (!is.null(tv$err)) return(tags$div(class = "text-danger", tv$err))
    f <- tv$fit; if (is.null(f)) return(.help("Choose the Ecospace maps folder above and the observed series, and press Compare the time series."))
    ff <- f[n >= 2]; box <- function(n, lab, col = "#7a3e0c") tags$div(class = "dg-box", tags$span(class = "dg-num", style = paste0("color:", col), n), " ", lab)
    yr <- range(tv$pred$year); yo <- range(tv$obs[kind %in% c("biomass", "catch"), year])
    tagList(
      if (yr[1] > yo[2] || yr[2] < yo[1]) tags$div(class = "alert alert-warning py-2 small", sprintf("The run covers %d-%d and the observations %d-%d: no year in common.", yr[1], yr[2], yo[1], yo[2])),
      box(nrow(ff), sprintf("series compared (%d observations); %d not fitted", sum(ff$n), nrow(f) - nrow(ff))),
      box(sum(ff$skill == "good"), "with good skill (MEF \u2265 0.5)", "#009E73"),
      box(sum(ff$skill == "fair"), "fair (MEF 0\u20130.5)", SEV_COL[["warn"]]),
      box(sum(ff$skill == "poor"), "poor (MEF < 0)", SEV_COL[["error"]]),
      .help(sprintf("Run years %d-%d. %s", yr[1], yr[2],
                    if (length(tv$unmatched)) paste0("Groups of the run without an observed series: ", paste(utils::head(tv$unmatched, 12), collapse = ", "), if (length(tv$unmatched) > 12) ", ..." , ".") else "")))
  })
  output$espts_table <- DT::renderDT({
    f <- tv$fit; req(f)
    keep <- intersect(c("name", "kind", "group", "weight", "n", "years", "q", "SS", "wSS", "r_log", "MEF", "RMSE", "RI", "bias", "skill",
                        "n_fit", "MEF_fit", "n_holdout", "MEF_holdout", "RMSE_holdout", "bias_holdout", "note"), names(f))
    f <- f[order(-fifelse(is.finite(wSS), wSS, -Inf)), keep, with = FALSE]
    DT::datatable(f, rownames = FALSE, class = "compact hover", options = list(pageLength = 25, dom = "ftip", scrollX = TRUE)) |>
      DT::formatSignif(intersect(c("q", "SS", "wSS", "r_log", "MEF", "RMSE", "RI", "bias", "MEF_fit", "MEF_holdout", "RMSE_holdout", "bias_holdout"), keep), 3) |>
      DT::formatStyle("skill", target = "row", backgroundColor = DT::styleEqual(c("poor", "fair"), c("#fbd5d2", "#ffefc7")))
  })
  output$espts_plot <- renderPlot(.sim_fig(input$espts_pick, tv, "Observed (points) and Ecospace (line, mean of the map, times q)"), res = 110,
                                  height = function() 120 + 230 * ceiling(max(1, length(input$espts_pick)) / 3))

  ## ---- Report: the checks run in this session --------------------------------
  output$dl <- downloadHandler(function() paste0("DiagnosEwE_", format(Sys.time(), "%Y%m%d"), ".zip"), function(file) {
    validate(need(!is.null(rv$ch) || !is.null(sv$fit) || !is.null(ev$fit) || !is.null(tv$fit), "Run at least one check first."))
    d <- file.path(tempdir(), paste0("dg_", as.integer(Sys.time()))); dir.create(d)
    w <- function(x, f) fwrite(x, file.path(d, f), sep = ";", dec = ",")
    txt <- c("DiagnosEwE - diagnostics of an EwE model", paste("Date:", format(Sys.time(), "%Y-%m-%d %H:%M")), "")
    if (!is.null(rv$ch)) {
      w(rv$ch, "ecopath_groups_checks.csv"); w(rv$pb$summary, "ecopath_prebal_slopes.csv"); w(rv$pb$span, "ecopath_prebal_span.csv"); w(rv$pb$off_slope, "ecopath_prebal_off_slope.csv")
      for (v in c("B", "PB", "QB")) wm_save(file.path(d, paste0("ecopath_prebal_", v, ".png")), .prebal_fig(v), width = 183, height = 120, units = "mm")
      wm_save(file.path(d, "ecopath_pq_by_group.png"), .pq_fig(), width = 183, height = 230, units = "mm")
      wm_save(file.path(d, "ecopath_ee_by_group.png"), .ee_fig(), width = 183, height = 240, units = "mm")
      txt <- c(txt, paste("Ecopath model:", rv$x$source),
               "Rules: DiagnosEwE/lib_ecopath_checks.R (CHECK_LIMITS), from Heymans et al. 2016, Ecological Modelling 331: 173-184, doi:10.1016/j.ecolmodel.2015.12.007,",
               "which summarises the PREBAL diagnostics of Link 2010, Ecological Modelling, doi:10.1016/j.ecolmodel.2010.03.012.",
               "Own choices: mammals and birds keep their low P/Q without a warning; groups off a PREBAL slope = standardised residual beyond 2.", "")
    }
    if (!is.null(sv$fit)) {
      w(sv$fit, "ecosim_fit_by_series.csv"); if (!is.null(sv$aic)) w(sv$aic, "ecosim_aic.csv")
      w(ecosim_fit_table(sv$obs, sv$pred, sv$fit), "ecosim_observed_predicted.csv")
      pk <- sv$fit[n >= 2][order(-wSS)]$series
      wm_save(file.path(d, "ecosim_fit_worst12.png"), .sim_fig(utils::head(pk, 12)), width = 183, height = 30 + 52 * ceiling(min(12, length(pk)) / 3), units = "mm")
      txt <- c(txt, paste("Ecosim run:", input$sim_dir), paste("Observed series:", input$sim_obs),
               if (!is.null(sv$hold)) paste("Hold-out years from", sv$hold), "Statistics: DiagnosEwE/lib_ecosim_checks.R (definitions and references in its header).", "")
    }
    if (!is.null(ev$fit)) {
      w(ev$fit, "ecospace_fit_by_group.csv")
      for (g in utils::head(ev$fit[n_cells >= 5][order(D)]$group, 6))
        wm_save(file.path(d, paste0("ecospace_maps_", gsub("[^A-Za-z0-9]+", "_", g), ".png")), .esp_fig(g), width = 183, height = 90, units = "mm")
      txt <- c(txt, paste("Ecospace maps:", input$esp_dir), paste("Observed distributions:", input$esp_obs),
               sprintf("Maps averaged over time steps %s.", paste(range(attr(ev$pred, "steps")), collapse = "-")),
               "Statistics: DiagnosEwE/lib_ecospace_checks.R (definitions and references in its header).", "")
    }
    if (!is.null(tv$fit)) {
      w(tv$fit, "ecospace_timeseries_fit_by_series.csv"); w(ecosim_fit_table(tv$obs, tv$pred, tv$fit), "ecospace_timeseries_observed_predicted.csv")
      pk <- tv$fit[n >= 2][order(-wSS)]$series
      if (length(pk)) wm_save(file.path(d, "ecospace_timeseries_fit_worst12.png"), .sim_fig(utils::head(pk, 12), tv, "Observed (points) and Ecospace (line, times q)"),
                              width = 183, height = 30 + 52 * ceiling(min(12, length(pk)) / 3), units = "mm")
      txt <- c(txt, paste("Ecospace run (time series):", input$esp_dir), paste("Observed series:", input$espts_obs),
               "Ecospace values: each time step's map averaged over the water cells, weighted by cell area, then averaged by year (DiagnosEwE/lib_ecospace_checks.R, ecospace_read_ts).", "")
    }
    writeLines(c(txt, "Nothing in the model was changed."), file.path(d, "README.txt"))
    old <- setwd(d); on.exit(setwd(old))
    if (requireNamespace("zip", quietly = TRUE)) zip::zip(file, list.files(".")) else utils::zip(file, list.files("."), flags = "-q")
  })
}
shinyApp(ui, server)
