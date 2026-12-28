## EwE tool suite - the home page of the suite. This file: shared/home/app.R
## =================================================================
## Created by: Daniel Vilas
##
## One card per tool. "Open" starts the tool in its own R process in the
## background (on a free local port) and opens it in a new browser tab:
##   WMed-EwEbuilder  the Quarto page (quarto serve WMed-EwEbuilder.qmd);
##                    the first start renders the page (1-3 minutes)
##   DietMiner, EwERunner  shiny::runApp(<tool folder>)
##   DiagnosEwE         when it exists (DiagnosEwE/app.R)
## The tools stop when this R session ends, or with Stop.
## Started by start.R in the repository folder: source("start.R")
## =================================================================

suppressPackageStartupMessages(library(shiny))
.repo <- normalizePath(file.path(getwd(), "..", ".."))
source(file.path(.repo, "shared", "suite_style.R"))
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

TOOLS <- list(
  builder = list(name = "WMed-EwEbuilder", logo = "wmed_ewebuilder_logo_map4.png", col = "wmed_ewebuilder", dir = "WMed-EwEbuilder", kind = "quarto",
                 what = "Builds the EwE inputs for the Western Mediterranean (or a region inside it): biomass, fisheries, P/B, Q/B, traits, diets, environmental drivers and Ecospace maps.",
                 first = "The first start renders the page: 1-3 minutes."),
  diet = list(name = "DietMiner", logo = "dietminer_logo.png", col = "dietminer", dir = "DietMiner", kind = "shiny",
              what = "Diets of marine organisms from the scientific and grey literature: find papers, read their diet data with AI, validate it and export it to the diet database.",
              first = ""),
  runner = list(name = "EwERunner", logo = "ewerunner_logo.png", col = "ewerunner", dir = "EwERunner", kind = "shiny",
                what = "Ecosim and Ecospace runs under different parameter configurations: single runs, batches, maps and comparisons; check a run in DiagnosEwE (needs Docker).",
                first = ""),
  diag = list(name = "DiagnosEwE", logo = "diagnosewe_logo.png", col = "diagnosewe", dir = "DiagnosEwE", kind = "shiny",
               what = "Diagnostics of EwE models: Ecopath before balancing (flags, PREBAL, EE), Ecosim fit to the time series (skill, hold-out years, AIC) and Ecospace fit to observed distributions.", first = ""),
  mse = list(name = "MSEwE", logo = "msewe_logo.png", col = "msewe", dir = "MSEwE", kind = "shiny",
             what = "Management strategy evaluation of EwE models in a closed loop: assessment error, harvest rules, and governance (compliance, inertia) over operating models and replicates (needs Rpath).", first = ""))

## the Quarto program: on the PATH, set in QUARTO_PATH, or the copy inside RStudio
.quarto <- function() {
  cand <- c(Sys.getenv("QUARTO_PATH"), Sys.which("quarto"),
            "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto",
            "/Applications/RStudio.app/Contents/MacOS/quarto/bin/quarto",
            "/usr/local/bin/quarto", "/opt/homebrew/bin/quarto", "/opt/quarto/bin/quarto",
            "C:/Program Files/Quarto/bin/quarto.exe",
            "C:/Program Files/RStudio/resources/app/bin/quarto/bin/quarto.exe",
            file.path(Sys.getenv("LOCALAPPDATA"), "Programs", "Quarto", "bin", "quarto.exe"))
  cand <- cand[nzchar(cand) & file.exists(cand)]
  if (length(cand)) unname(cand[1]) else ""
}
.up <- function(port) isTRUE(suppressWarnings(tryCatch({ con <- url(sprintf("http://127.0.0.1:%d", port)); open(con); close(con); TRUE },
                                                       error = function(e) FALSE)))
.run <- new.env()          # running tools: list(proc, port, log)

ui <- bslib::page_fluid(theme = suite_theme("wmed_ewebuilder"),
  tags$head(tags$title("EwE-toolkit"), tags$style(HTML(paste0(suite_css("wmed_ewebuilder"), "
    .home-head{display:flex;align-items:center;gap:1rem;flex-wrap:wrap;margin:1.2rem 0 .4rem}
    .home-head h1{font-size:1.8rem;margin:0;color:#0b4f6c}
    .tool{border:1px solid #d5e0e8;border-radius:12px;padding:1rem;height:100%;display:flex;flex-direction:column;gap:.5rem;background:#fff}
    .tool img{max-height:124px;max-width:100%;object-fit:contain;align-self:flex-start}
    .tool h3{font-size:1.15rem;margin:0}
    .tool .what{flex:1;color:#333}
    .tool .first{font-size:.85rem;color:#666}
    .tool.planned{opacity:.6}"))),
    tags$script(HTML("Shiny.addCustomMessageHandler('home_open', function(u){ window.open(u, '_blank'); });"))),
  tags$div(class = "home-head",
    if (suite_resources(.repo)) tags$img(src = "suite-img/imares_logo.png", height = "46", alt = "iMARES"),
    tags$h1("EwE-toolkit"),
    tags$span(class = "text-muted", "Ecopath with Ecosim tools for the Western Mediterranean")),
  tags$p(class = "text-muted", "Click Open: the tool starts in the background and opens in a new tab (allow pop-ups for this page, or use the link that appears). Keep this tab and R open while you work; the tools stop when you close R or click Stop."),
  bslib::layout_columns(col_widths = c(6, 6, 6, 6),
    !!!lapply(names(TOOLS), function(id) { t <- TOOLS[[id]]
      planned <- !file.exists(file.path(.repo, t$dir, if (t$kind == "quarto") "WMed-EwEbuilder.qmd" else "app.R"))
      tags$div(class = paste("tool", if (planned) "planned"),
        if (!is.na(t$logo)) tags$img(src = paste0("suite-img/", t$logo), alt = t$name) else tags$h3(t$name),
        tags$div(class = "what", t$what),
        if (nzchar(t$first)) tags$div(class = "first", t$first),
        if (planned) tags$div(class = "first", "Not available yet.")
        else tags$div(actionButton(paste0("open_", id), paste("Open", t$name), class = "btn-primary"),
                      actionButton(paste0("stop_", id), "Stop", class = "btn-default ms-1"),
                      if (t$kind == "quarto") actionButton("rstudio_builder", "Open in RStudio instead", class = "btn-default ms-1")),
        uiOutput(paste0("st_", id)))
    })))

server <- function(input, output, session) {
  tick <- reactiveVal(0)
  start <- function(id) {
    t <- TOOLS[[id]]; r <- .run[[id]]
    if (!is.null(r) && r$proc$is_alive() && .up(r$port)) { session$sendCustomMessage("home_open", sprintf("http://127.0.0.1:%d", r$port)); return() }
    port <- httpuv::randomPort(); dir <- file.path(.repo, t$dir); log <- file.path(tempdir(), paste0(t$name, "_log.txt"))
    if (t$kind == "quarto") {
      q <- .quarto()
      if (!nzchar(q)) return(showNotification("Quarto not found: install it from quarto.org (or open the page in RStudio: 'Open in RStudio instead').", type = "error", duration = 12))
      proc <- processx::process$new(q, c("serve", "WMed-EwEbuilder.qmd", "--port", port), wd = dir,
                                    stdout = log, stderr = "2>&1", supervise = TRUE,
                                    env = c("current", QUARTO_R = R.home("bin")))
      wait <- 600
    } else {
      proc <- callr::r_bg(function(dir, port) shiny::runApp(dir, port = port, host = "127.0.0.1", launch.browser = FALSE),
                          args = list(dir = dir, port = port), stdout = log, stderr = "2>&1", supervise = TRUE)
      wait <- 90
    }
    assign(id, list(proc = proc, port = port, log = log), envir = .run)
    ok <- FALSE
    withProgress(message = paste("Starting", t$name), detail = t$first, value = 0.05, {
      for (i in seq_len(wait * 2)) { Sys.sleep(0.5); setProgress(min(0.95, i / (wait * 2) * 3))
        if (.up(port)) { ok <- TRUE; break }; if (!proc$is_alive()) break }
    })
    if (ok) session$sendCustomMessage("home_open", sprintf("http://127.0.0.1:%d", port))
    else showNotification(paste0(t$name, " did not start: ", paste(utils::tail(readLines(log, warn = FALSE), 4), collapse = " | ")), type = "error", duration = 20)
    tick(tick() + 1)
  }
  for (.id in names(TOOLS)) local({ id <- .id
    observeEvent(input[[paste0("open_", id)]], start(id), ignoreInit = TRUE)
    observeEvent(input[[paste0("stop_", id)]], { r <- .run[[id]]; if (!is.null(r) && r$proc$is_alive()) r$proc$kill(); tick(tick() + 1) }, ignoreInit = TRUE)
    output[[paste0("st_", id)]] <- renderUI({ tick(); invalidateLater(5000)
      r <- .run[[id]]; if (is.null(r)) return(NULL)
      if (r$proc$is_alive()) tags$div(class = "small", tags$span(style = "color:#2e7d32", "\u25cf running "),
                                      tags$a(href = sprintf("http://127.0.0.1:%d", r$port), target = "_blank", sprintf("http://127.0.0.1:%d", r$port)))
      else tags$div(class = "small text-muted", "stopped") })
  })
  observeEvent(input$rstudio_builder, {
    f <- file.path(.repo, "WMed-EwEbuilder", "WMed-EwEbuilder.qmd")
    if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
      rstudioapi::navigateToFile(f)
      showNotification("Opened in RStudio: switch the editor to Source and click Run Document.", duration = 12)
    } else showNotification(paste("Open", f, "in RStudio and click Run Document."), duration = 15)
  })
  session$onSessionEnded(function() NULL)     # the tools keep running while R is open
}

shinyApp(ui, server)
