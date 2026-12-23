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
##   5 Report   the tables and figures in one zip
## Ecosim (fit, skill, holdout) and Ecospace (spatial fit, cross-validation)
## come next.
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
source(file.path(.repo, "DiagnosEwE", "lib_ecopath_checks.R"))
out_dir <- tryCatch({ source(file.path(.repo, "WMed-EwEbuilder", "wmed_paths.R")); wmed_set_paths(git_dir = .repo, quiet = TRUE); get("out_dir", envir = .GlobalEnv) },
                    error = function(e) NA_character_)
.def_dir <- if (!is.na(out_dir) && dir.exists(file.path(out_dir, "ewe_import"))) file.path(out_dir, "ewe_import") else ""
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
            "EE_pred and EE_fish its two parts; RA = respiration / assimilation; RB = respiration / biomass. Limits: CHECK_LIMITS in DiagnosEwE/lib_ecopath_checks.R."),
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
  bslib::nav_panel(suite_tab("5", "Report"), value = "5 Report",
    .card("Report", step = "5", icon = "\U0001f4e6",
      .help("All tables (csv: ';' columns, ',' decimals) and figures (png) of this check, with a README giving the model, the date and the rules used."),
      downloadButton("dl", "Download the report (.zip)", class = "btn-primary btn-sm")))
)))

server <- function(input, output, session) {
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
          sprintf("groups with EE above 1 (predation alone in %d, catch alone in %d)", sum(ch$EE_pred > 1, na.rm = TRUE), sum(ch$EE_fish > 1, na.rm = TRUE)), SEV_COL[["error"]]),
      box(sprintf("%.1f", rv$pb$span$orders_of_magnitude), paste0("orders of magnitude of biomass (expected 5-7): ", rv$pb$span$flag), "#7a3e0c"),
      .help("Next: 2 Groups for the flags of each group, 3 PREBAL for the trophic structure, 4 Balance for EE."))
  })
  output$groups <- DT::renderDT({
    ch <- rv$ch; req(ch); if (isTRUE(input$flagged)) ch <- ch[severity != "ok"]
    ch <- ch[order(match(severity, c("error", "warn", "ok")), -fifelse(is.finite(EE), EE, -1))]   # worst first
    lead <- c("num", "name", "severity", "flags", "TL", "B", "PB", "QB", "PQ", "EE", "EE_pred", "EE_fish")
    ch <- ch[, c(lead, setdiff(names(ch), lead)), with = FALSE]
    num <- c("TL", "B", "PB", "QB", "PQ", "EE_input", "U", "landings", "discards", "catch", "F", "M2", "EE", "EE_pred", "EE_fish", "RA", "RB", "diet_sum", "cannibalism")
    txt <- match(c("flags", "main_predators"), names(ch)) - 1L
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
  output$dl <- downloadHandler(function() paste0("DiagnosEwE_ecopath_", format(Sys.time(), "%Y%m%d"), ".zip"), function(file) {
    req(rv$ch); d <- file.path(tempdir(), paste0("dg_", as.integer(Sys.time()))); dir.create(d)
    w <- function(x, f) fwrite(x, file.path(d, f), sep = ";", dec = ",")
    w(rv$ch, "groups_checks.csv"); w(rv$pb$summary, "prebal_slopes.csv"); w(rv$pb$span, "prebal_span.csv"); w(rv$pb$off_slope, "prebal_off_slope.csv")
    for (v in c("B", "PB", "QB")) wm_save(file.path(d, paste0("prebal_", v, ".png")), .prebal_fig(v), width = 183, height = 120, units = "mm")
    wm_save(file.path(d, "pq_by_group.png"), .pq_fig(), width = 183, height = 230, units = "mm")
    wm_save(file.path(d, "ee_by_group.png"), .ee_fig(), width = 183, height = 240, units = "mm")
    writeLines(c("DiagnosEwE - Ecopath diagnostics", paste("Model:", rv$x$source), paste("Date:", format(Sys.time(), "%Y-%m-%d %H:%M")),
                 "Rules: DiagnosEwE/lib_ecopath_checks.R (CHECK_LIMITS), from Heymans et al. 2016, Ecological Modelling 331: 173-184, doi:10.1016/j.ecolmodel.2015.12.007,",
                 "which summarises the PREBAL diagnostics of Link 2010, Ecological Modelling, doi:10.1016/j.ecolmodel.2010.03.012.",
                 "Own choices: mammals and birds keep their low P/Q without a warning; groups off a PREBAL slope = standardised residual beyond 2.",
                 "Nothing in the model was changed."), file.path(d, "README.txt"))
    old <- setwd(d); on.exit(setwd(old))
    if (requireNamespace("zip", quietly = TRUE)) zip::zip(file, list.files(".")) else utils::zip(file, list.files("."), flags = "-q")
  })
}
shinyApp(ui, server)
