## EwE tool suite - DietMiner. This file: apps/DietMiner/app.R
## =================================================================
## DietMiner - diet data from papers, reports and grey literature
## Created by: Daniel Vilas
##
## Reads predator diets (stomach contents, stable isotopes, metabarcoding)
## from PDFs in any language - old and scanned ones too - with an AI model,
## checks every record, lets a curator accept or correct it next to the
## page it came from, and writes the records in the format of the group's
## trophic database (metaweb template, DATA_ENTRY tab), ready for dietcalcR
## and WMed-EwEbuilder.
##
##   1 Sources   the metaweb template; the library of sources (one folder
##               each, kept between sessions); add PDFs; the reference
##   2 Extract   engine: Claude API (best on tables, scans and old
##               languages; the pages are sent to Anthropic) or a local
##               model with Ollama (nothing leaves the computer); pages
##   3 Validate  records with their checks and codes, the page beside the
##               selected record, accept / reject / edit, second reading
##   4 Export    DATA_ENTRY rows (template columns), new taxonomic codes,
##               reference row and the extraction log (.xlsx, .csv)
##
## Start it from R in the repository folder:  shiny::runApp("apps/DietMiner")
## The library is kept in <out_dir>/dietminer/ (or ~/DietMiner).
## =================================================================

suppressPackageStartupMessages({ library(shiny); library(data.table); library(ggplot2) })
.find_repo <- function(d = getwd()) { for (i in 1:5) { if (file.exists(file.path(d, "scripts", "wmed_paths.R"))) return(d); d <- dirname(d) }; NA_character_ }
.app_dir <- getwd(); .repo <- .find_repo()
source(file.path(.app_dir, "lib_dietminer.R"))
out_dir <- tryCatch({ source(file.path(.repo, "scripts", "wmed_paths.R")); wmed_set_paths(git_dir = .repo, quiet = TRUE); get("out_dir", envir = .GlobalEnv) },
                    error = function(e) NA_character_)
LIB_DIR <- if (is.null(out_dir) || is.na(out_dir)) path.expand("~/DietMiner") else file.path(out_dir, "dietminer")
dir.create(LIB_DIR, recursive = TRUE, showWarnings = FALSE)
SETTINGS <- file.path(LIB_DIR, "settings.json")       # template path and names only - never the API key
.settings <- function() if (file.exists(SETTINGS)) jsonlite::read_json(SETTINGS) else list()
.save_settings <- function(...) { s <- modifyList(.settings(), list(...)); jsonlite::write_json(s, SETTINGS, auto_unbox = TRUE, pretty = TRUE) }

.card <- function(title, ...) bslib::card(bslib::card_header(title), bslib::card_body(...))
.help <- function(...) tags$div(class = "text-muted small mb-2", ...)
.nav_style <- if (exists("navbar_options", asNamespace("bslib"))) list(navbar_options = bslib::navbar_options(bg = "#3d5a40", theme = "dark")) else
  list(bg = "#3d5a40", inverse = TRUE)
SHOW_COLS <- c("rec_id", "status", "severity", "flags", "predator_as_written", "predator_code", "prey_as_written", "prey_english", "prey_scientific",
               "prey_code", "prey_match", "is_subtotal", "weight", "number", "frequency", "iri", "volume", "sia_mean", "presence", "predator_number",
               "page", "table", "confidence", "found_on_page", "verdict", "verdict_note", "curator_note")
EDITABLE <- c("predator_code", "prey_scientific", "prey_code", "weight", "number", "frequency", "iri", "volume", "sia_mean", "presence", "predator_number", "page", "curator_note")

ui <- do.call(bslib::page_navbar, c(.nav_style, list(
  title = "DietMiner", id = "nav", fillable = FALSE,
  header = tags$head(tags$style(HTML("
    .dm-page img{max-width:100%;border:1px solid #ccc} .dataTables_wrapper{font-size:12.5px}
    .dm-ev{font-family:monospace;background:#f6f6f2;padding:6px;border-radius:4px;white-space:pre-wrap}
    .sev-error{background:#f8d7da!important} .sev-warn{background:#fff3cd!important}"))),

  bslib::nav_panel("1 Sources",
    bslib::layout_columns(col_widths = c(5, 7),
      .card("Metaweb template",
        .help("The group's metaweb file (data_entry_metaweb.xlsx, even an empty copy): DietMiner takes the DATA_ENTRY columns, the taxonomic codes, the non-taxonomic groups and the regions from it."),
        textInput("tpl_path", "Path to the template (.xlsx)", value = .settings()$template %||% "", width = "100%"),
        fileInput("tpl_up", NULL, accept = ".xlsx", buttonLabel = "or upload it", width = "100%"),
        uiOutput("tpl_info"),
        textInput("person", "Person adding data", value = .settings()$person %||% "", width = "100%")),
      .card("Library",
        .help("Each source has its own folder in ", tags$code(LIB_DIR), " with the PDF, every answer of the model (raw/*.json) and the records as you leave them."),
        fileInput("pdf_up", "Add PDF(s)", multiple = TRUE, accept = ".pdf", width = "100%"),
        DT::DTOutput("lib_tbl"),
        fluidRow(column(6, actionButton("open_src", "Open the selected source", class = "btn-primary mt-2")),
                 column(6, tags$div(class = "mt-2", textOutput("cur_src", inline = TRUE)))))),
    .card("Reference of the open source",
      fluidRow(column(8, textAreaInput("m_reference", "Reference (full citation)", rows = 2, width = "100%")),
               column(2, numericInput("m_year", "Year of publication", NA, width = "100%")),
               column(2, textInput("m_url", "DOI or URL", width = "100%"))),
      fluidRow(column(4, selectInput("m_r0", "Region_0", choices = "", width = "100%")),
               column(4, selectInput("m_r1", "Region_1 (Notarbartolo)", choices = "", width = "100%")),
               column(4, selectInput("m_r2", "Region_2 (MSFD)", choices = "", width = "100%"))),
      .help("Filled from the source after the extraction when empty; the regions are the template's lists (Region tab)."),
      actionButton("save_meta", "Save"))),

  bslib::nav_panel("2 Extract",
    bslib::layout_columns(col_widths = c(5, 7),
      .card("Engine",
        radioButtons("engine", NULL, c("Claude API" = "claude", "Local model (Ollama)" = "ollama"), inline = TRUE),
        conditionalPanel("input.engine == 'claude'",
          selectInput("cl_model", "Model", DM_CLAUDE_MODELS, width = "100%"),
          passwordInput("cl_key", "API key (empty = ANTHROPIC_API_KEY of the environment; kept in memory only)", width = "100%"),
          .help("Reads the PDF pages themselves (text, tables, scans, figures). The pages are sent to Anthropic: use the local model for sources that must not leave the computer.")),
        conditionalPanel("input.engine == 'ollama'",
          textInput("ol_url", "Ollama address", "http://localhost:11434", width = "100%"),
          fluidRow(column(8, selectInput("ol_model", "Model", choices = character(0), width = "100%")), column(4, actionButton("ol_list", "List models", class = "mt-4"))),
          radioButtons("ol_img", "Page images", c("Scanned pages only" = "auto", "Always" = "always", "Never (text only)" = "never"), inline = TRUE),
          .help("Nothing leaves the computer. Scanned pages need a vision model (e.g. qwen2.5vl, llama3.2-vision, gemma3); expect weaker readings of old tables than the Claude API - the checks and the second reading matter more here.")),
        textInput("pages", "Pages (empty = all; e.g. 3-9, 12)", width = "100%"),
        numericInput("chunk", "Pages per request", 8, min = 1, max = 40, width = "100%"),
        textAreaInput("extra", "Notes for the model (optional)", rows = 2, width = "100%",
                      placeholder = "e.g. Table 2 gives %W per size class; prey names in Catalan"),
        actionButton("go", "Extract", class = "btn-success"), actionButton("verify", "Second reading", class = "ms-2"),
        .help(class = "mt-2", "Second reading: the model checks each record against its page and says agree / wrong / unsure (column verdict).")),
      .card("Extraction log", tableOutput("log_tbl"), uiOutput("study_box")))),

  bslib::nav_panel("3 Validate",
    bslib::layout_columns(col_widths = c(12),
      .card("Checks", uiOutput("val_summary"),
        fluidRow(column(3, selectInput("f_sev", "Show", c("All" = "all", "Errors" = "error", "Warnings" = "warn", "OK" = "ok", "Pending" = "pending"), width = "100%")),
                 column(9, tags$div(class = "mt-4",
                   actionButton("acc", "Accept selected"), actionButton("rej", "Reject selected", class = "ms-1"),
                   actionButton("acc_ok", "Accept all without errors", class = "ms-1"), actionButton("reval", "Check again", class = "ms-1"),
                   actionButton("undo", "Back to pending", class = "ms-1")))),
        .help("Click a row to see its page and evidence. Double-click a cell to edit (codes, values, page, note); an edited code is kept as the curator's. Errors must be fixed or the record rejected before export."),
        DT::DTOutput("rec_tbl"))),
    bslib::layout_columns(col_widths = c(6, 6),
      .card("Page of the selected record", uiOutput("ev_box"), uiOutput("page_img")),
      .card("Diets: sum of each table (subtotal rows left out)", plotOutput("sum_plot", height = "420px"),
        .help("Each bar is one diet (predator subgroup x table); %W, %N and %IRI should reach about 100 when the table is complete."),
        textInput("code_q", "Find a code in the template", placeholder = "e.g. Merluccius, Nephrops, detritus", width = "100%"),
        tableOutput("code_hits")))),

  bslib::nav_panel("4 Export",
    .card("Records to export",
      fluidRow(column(4, checkboxGroupInput("x_status", "Status", c("accepted", "pending"), selected = "accepted")),
               column(4, checkboxInput("x_sub", "Leave out subtotal rows", TRUE), checkboxInput("x_err", "Leave out records with errors", TRUE)),
               column(4, textInput("curator", "Person correcting data", width = "100%"))),
      uiOutput("x_info"),
      downloadButton("dl_xlsx", "DATA_ENTRY workbook (.xlsx)"), downloadButton("dl_csv", "DATA_ENTRY rows (.csv)", class = "ms-1"),
      downloadButton("dl_all", "All sources: accepted records (.xlsx)", class = "ms-1"),
      .help(class = "mt-2", "The workbook has the template's DATA_ENTRY columns in their order, New_taxonomic_codes (names not in the template, with proposed codes to check in WoRMS), the Reference_list row and the extraction log. Paste the rows into the group's file or read them with dietcalcR. CSV: separator ';', decimal ','."),
      DT::DTOutput("x_prev"))),

  bslib::nav_panel("About", .card("How DietMiner works",
    tags$ol(
      tags$li("A source is read in chunks of pages. The model returns the study (reference, method, years, place) and one record per predator subgroup x prey x table, with the names as printed, their English and scientific names, the values as printed, the page, the table and the row copied verbatim."),
      tags$li("Names become the template's codes: scientific name, old name, genus, or a non-taxonomic group (detritus, unidentified fish, plastic...). Names not in the template get a proposed code in its style (Genu_spe) and go to New_taxonomic_codes."),
      tags$li("Checks: values in range (0-100 %, SIA 0-1), each diet's %W, %N and %IRI summing to about 100 (subtotal rows left out), stomachs a positive whole number, years before publication, places in the Mediterranean, codes of the template's lists (method, life stage, season, month), duplicates, low-confidence and figure readings, and for PDFs with text that each value is printed on its page."),
      tags$li("Second reading: the model checks every record against its page again."),
      tags$li("Nothing is exported until a curator accepts it. Every answer of the model is kept (raw/*.json) with the engine, model, date and prompt version, and the comments of each row say where it came from.")),
    tags$p(tags$strong("Privacy: "), "with the Claude API the pages are sent to Anthropic for processing; with Ollama everything stays on the computer. The API key is never written to disk.")))
)))

server <- function(input, output, session) {
  rv <- reactiveValues(ref = NULL, src = NULL, dir = NULL, state = NULL, tick = 0, page = NULL)
  ## --- template ---
  observe({
    p <- input$tpl_path; if (!nzchar(p) || !file.exists(p)) return()
    r <- tryCatch(dm_read_template(p), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(r)) return(); rv$ref <- r; .save_settings(template = p)
    rg <- r$regions
    if (nrow(rg)) { updateSelectInput(session, "m_r0", choices = c("", unique(na.omit(rg$Region_0))))
      updateSelectInput(session, "m_r1", choices = c("", unique(na.omit(rg$Region_1)))); updateSelectInput(session, "m_r2", choices = c("", unique(na.omit(rg$Region_2)))) }
  })
  observeEvent(input$tpl_up, { f <- file.path(LIB_DIR, "metaweb_template.xlsx"); file.copy(input$tpl_up$datapath, f, overwrite = TRUE); updateTextInput(session, "tpl_path", value = f) })
  observeEvent(input$person, .save_settings(person = input$person), ignoreInit = TRUE)
  output$tpl_info <- renderUI({ r <- rv$ref; if (is.null(r)) return(.help("No template yet: records can be extracted, but codes and regions need it."))
    .help(sprintf("%d DATA_ENTRY columns, %s taxonomic codes, %s non-taxonomic groups, %s regions.", length(r$columns),
                  format(nrow(r$taxa), big.mark = ","), nrow(r$groups), nrow(r$regions))) })
  ## --- library ---
  lib <- reactive({ rv$tick; dm_library(LIB_DIR) })
  output$lib_tbl <- DT::renderDT(DT::datatable(lib(), selection = "single", rownames = FALSE, options = list(pageLength = 8, dom = "tp")))
  observeEvent(input$pdf_up, {
    for (i in seq_len(nrow(input$pdf_up))) {
      id <- dm_source_id(input$pdf_up$name[i]); d <- file.path(LIB_DIR, id); dir.create(d, showWarnings = FALSE)
      file.copy(input$pdf_up$datapath[i], file.path(d, "source.pdf"))
      dm_save(d, list(meta = list(file = input$pdf_up$name[i], person = input$person), study = list(), records = data.table(), log = data.table()))
    }
    rv$tick <- rv$tick + 1; showNotification(sprintf("%d source(s) added - select one and open it.", nrow(input$pdf_up)))
  })
  .open <- function(id) {
    d <- file.path(LIB_DIR, id); s <- dm_load(d); if (is.null(s)) return()
    rv$src <- id; rv$dir <- d; rv$state <- s; rv$page <- NULL
    m <- s$meta; st <- s$study
    updateTextAreaInput(session, "m_reference", value = m$reference %||% st$reference %||% "")
    updateNumericInput(session, "m_year", value = m$year %||% st$year_publication %||% NA)
    updateTextInput(session, "m_url", value = m$url %||% st$doi_url %||% "")
    for (k in c("r0", "r1", "r2")) updateSelectInput(session, paste0("m_", k), selected = m[[paste0("region_", substr(k, 2, 2))]] %||% "")
  }
  observeEvent(input$open_src, { i <- input$lib_tbl_rows_selected; if (!length(i)) return(showNotification("Select a source first.")); .open(lib()$id[i]) })
  output$cur_src <- renderText(if (is.null(rv$src)) "No source open." else paste("Open:", rv$state$meta$file))
  .meta <- function() list(file = rv$state$meta$file, person = input$person, reference = input$m_reference, year = input$m_year, url = input$m_url,
                           region_0 = input$m_r0, region_1 = input$m_r1, region_2 = input$m_r2, curator = input$curator)
  .store <- function() { s <- rv$state; s$meta <- modifyList(s$meta %||% list(), .meta()); rv$state <- s; dm_save(rv$dir, s); rv$tick <- rv$tick + 1 }
  observeEvent(input$save_meta, { req(rv$state); .store(); showNotification("Saved.") })
  .pdf <- reactive({ req(rv$dir); file.path(rv$dir, "source.pdf") })
  .text <- reactive({ rv$src; dm_page_text(.pdf()) })
  ## --- extraction ---
  observeEvent(input$ol_list, { m <- dm_ollama_models(input$ol_url)
    if (!length(m)) showNotification("Ollama not reachable or no models: install Ollama and pull a model (e.g. ollama pull qwen2.5vl).", type = "warning", duration = 10)
    updateSelectInput(session, "ol_model", choices = m) })
  .key <- function() if (nzchar(input$cl_key)) input$cl_key else Sys.getenv("ANTHROPIC_API_KEY")
  observeEvent(input$go, {
    if (is.null(rv$state)) return(showNotification("Open a source first (1 Sources).", type = "warning"))
    if (input$engine == "ollama" && !nzchar(input$ol_model %||% "")) return(showNotification("Choose an Ollama model (List models).", type = "warning"))
    pdf <- .pdf(); pg <- dm_parse_pages(input$pages, dm_pages(pdf))
    withProgress(message = "Reading the source", value = 0, {
      res <- dm_extract(pdf, input$engine, pg, input$chunk, model = if (input$engine == "claude") input$cl_model else input$ol_model,
                        key = .key(), url = input$ol_url, images = switch(input$ol_img, always = TRUE, never = FALSE, "auto"),
                        save_dir = rv$dir, progress = function(v, d) setProgress(v, detail = d), extra = input$extra)
    })
    s <- rv$state; s$log <- rbind(s$log %||% data.table(), res$log, fill = TRUE)
    if (nrow(res$records)) {
      old <- s$records %||% data.table()
      ## records of pages read again replace the old ones of those pages
      if (nrow(old)) old <- old[!as.integer(page) %in% pg]
      r <- res$records; if (nrow(old)) r[, rec_id := sprintf("r%04d", nrow(old) + seq_len(.N))]
      r <- if (!is.null(rv$ref)) dm_codes(r, rv$ref) else r[, `:=`(prey_code = NA_character_, prey_match = "none", predator_code = NA_character_, predator_match = "none")]
      s$records <- rbind(old, r, fill = TRUE)
    }
    s$study <- modifyList(res$study, s$study %||% list())
    s$records <- dm_validate(s$records, s$study, .text())
    rv$state <- s
    if (!nzchar(input$m_reference) && !is.null(s$study$reference)) updateTextAreaInput(session, "m_reference", value = s$study$reference)
    if (is.na(input$m_year) && !is.null(s$study$year_publication)) updateNumericInput(session, "m_year", value = s$study$year_publication)
    if (!nzchar(input$m_url) && !is.null(s$study$doi_url)) updateTextInput(session, "m_url", value = s$study$doi_url)
    .store()
    e <- res$log[ok == FALSE]
    showNotification(sprintf("%d record(s) read%s.", nrow(res$records), if (nrow(e)) paste0("; ", nrow(e), " request(s) failed: ", e$error[1]) else ""),
                     type = if (nrow(e)) "warning" else "message", duration = 10)
  })
  observeEvent(input$verify, {
    req(rv$state); r <- rv$state$records; if (!nrow(r)) return(showNotification("No records yet."))
    withProgress(message = "Second reading", value = 0.3, {
      r <- dm_verify(.pdf(), r, input$engine, if (input$engine == "claude") input$cl_model else input$ol_model, .key(), input$ol_url) })
    s <- rv$state; s$records <- r; rv$state <- s; .store()
    showNotification(sprintf("Second reading: %d agree, %d wrong, %d unsure.", sum(r$verdict %in% "agree"), sum(r$verdict %in% "wrong"), sum(r$verdict %in% "unsure")), duration = 10)
  })
  output$log_tbl <- renderTable({ l <- rv$state$log; if (is.null(l) || !nrow(l)) return(NULL)
    l[, .(time, pages, engine, model, ok, records = n_records, cut, tokens_in = in_tokens, tokens_out = out_tokens, s = seconds, error = substr(error, 1, 80))] })
  output$study_box <- renderUI({ st <- rv$state$study; if (is.null(st) || !length(st)) return(NULL)
    tags$div(tags$h6("Study (as read)"), tags$pre(class = "dm-ev", paste(sprintf("%s: %s", names(st), vapply(st, function(x) paste(unlist(x), collapse = "; "), "")), collapse = "\n"))) })
  ## --- validation ---
  recs <- reactive({ r <- rv$state$records; if (is.null(r) || !nrow(r)) return(data.table()); r })
  view <- reactive({ r <- copy(recs()); if (!nrow(r)) return(r)
    f <- input$f_sev; if (f %in% c("error", "warn", "ok")) r <- r[severity == f] else if (f == "pending") r <- r[status == "pending"]
    for (k in setdiff(SHOW_COLS, names(r))) set(r, j = k, value = NA); r[, SHOW_COLS, with = FALSE] })
  output$val_summary <- renderUI({ r <- recs(); if (!nrow(r)) return(.help("No records: open a source and extract it."))
    tags$p(sprintf("%d records: %d errors, %d warnings, %d ok | %d accepted, %d rejected, %d pending | prey codes: %d from the template, %d groups, %d new, %d missing",
                   nrow(r), sum(r$severity == "error"), sum(r$severity == "warn"), sum(r$severity == "ok"), sum(r$status == "accepted"), sum(r$status == "rejected"),
                   sum(r$status == "pending"), sum(r$prey_match %in% c("name", "old name", "genus", "curator")), sum(r$prey_match %in% "group"),
                   sum(r$prey_match %in% "new"), sum(is.na(r$prey_code)))) })
  output$rec_tbl <- DT::renderDT({
    v <- view(); ed <- which(names(v) %in% EDITABLE) - 1
    DT::datatable(v, rownames = FALSE, selection = "multiple", editable = list(target = "cell", disable = list(columns = setdiff(seq_along(v) - 1, ed))),
                  options = list(pageLength = 25, scrollX = TRUE, dom = "ftip", columnDefs = list(list(width = "260px", targets = which(names(v) == "flags") - 1)))) |>
      DT::formatStyle("severity", target = "row", backgroundColor = DT::styleEqual(c("error", "warn"), c("#f8d7da", "#fff3cd")))
  })
  .set <- function(ids, col, val) { s <- rv$state; s$records[rec_id %in% ids, (col) := val]; rv$state <- s; .store() }
  .sel_ids <- function() { i <- input$rec_tbl_rows_selected; if (!length(i)) { showNotification("Select rows first."); return(character(0)) }; view()$rec_id[i] }
  observeEvent(input$acc, { ids <- .sel_ids(); if (length(ids)) .set(ids, "status", "accepted") })
  observeEvent(input$rej, { ids <- .sel_ids(); if (length(ids)) .set(ids, "status", "rejected") })
  observeEvent(input$undo, { ids <- .sel_ids(); if (length(ids)) .set(ids, "status", "pending") })
  observeEvent(input$acc_ok, { r <- recs(); ids <- r[severity != "error" & status == "pending", rec_id]; if (length(ids)) .set(ids, "status", "accepted")
    showNotification(sprintf("%d record(s) accepted.", length(ids))) })
  observeEvent(input$reval, { req(rv$state); s <- rv$state; r <- s$records
    if (!is.null(rv$ref)) r <- dm_codes(r, rv$ref); s$records <- dm_validate(r, s$study, .text()); rv$state <- s; .store() })
  observeEvent(input$rec_tbl_cell_edit, {
    e <- input$rec_tbl_cell_edit; v <- view(); col <- names(v)[e$col + 1]; id <- v$rec_id[e$row]
    s <- rv$state; r <- s$records
    val <- if (col %in% c("predator_code", "prey_scientific", "prey_code", "curator_note")) as.character(e$value) else suppressWarnings(as.numeric(e$value))
    if (!col %in% names(r)) set(r, j = col, value = if (is.character(val)) NA_character_ else NA_real_)
    r[rec_id == id, (col) := val]
    if (col == "prey_code") r[rec_id == id, prey_match := "curator"]
    if (col == "predator_code") r[rec_id == id, predator_match := "curator"]
    if (col == "prey_scientific") r[rec_id == id, prey_match := NA_character_]
    if (!is.null(rv$ref)) r <- dm_codes(r, rv$ref)
    s$records <- dm_validate(r, s$study, .text()); rv$state <- s; .store()
  })
  ## page of the selected record
  observeEvent(input$rec_tbl_rows_selected, { i <- input$rec_tbl_rows_selected; if (length(i)) rv$page <- view()[i[length(i)]] }, ignoreNULL = FALSE)
  output$ev_box <- renderUI({ r <- rv$page; if (is.null(r) || !nrow(r)) return(.help("Select a record."))
    full <- recs()[rec_id == r$rec_id]
    tags$div(tags$b(sprintf("%s - %s (%s)", full$predator_as_written, full$prey_as_written, full$rec_id)),
             tags$div(class = "dm-ev", sprintf("Page %s, %s\n%s", full$page, full$table %||% "", full$evidence %||% "")),
             if (nzchar(full$flags %||% "")) tags$div(class = "small text-danger mt-1", full$flags)) })
  output$page_img <- renderUI({ r <- rv$page; if (is.null(r) || !nrow(r) || is.na(r$page)) return(NULL)
    p <- as.integer(r$page); n <- dm_pages(.pdf()); if (p < 1 || p > n) return(.help("Page number outside the file."))
    f <- file.path(rv$dir, "pages", sprintf("p%03d.png", p)); dir.create(dirname(f), showWarnings = FALSE)
    if (!file.exists(f)) dm_page_png(.pdf(), p, 110, f)
    tags$div(class = "dm-page", tags$img(src = paste0("data:image/png;base64,", base64enc::base64encode(f)))) })
  output$sum_plot <- renderPlot({ r <- recs(); if (!nrow(r)) return(NULL)
    r <- copy(r)[!is_subtotal %in% TRUE]
    for (v in c("weight", "number", "iri")) set(r, i = which(r[[v]] < 0 | r[[v]] > 100), j = v, value = NA_real_)   # misread values left out, as in the checks
    r[, diet := substr(gsub("\\|(NA\\|)+", "|", gsub("\\|NA$", "", diet_key)), 1, 70)]
    s <- melt(r[, .(weight = sum(weight, na.rm = TRUE) * NA^all(is.na(weight)), number = sum(number, na.rm = TRUE) * NA^all(is.na(number)),
                    iri = sum(iri, na.rm = TRUE) * NA^all(is.na(iri))), by = diet], id.vars = "diet", na.rm = TRUE)
    if (!nrow(s)) return(NULL)
    ggplot(s, aes(value, diet, fill = variable)) + geom_col(position = "dodge") + geom_vline(xintercept = c(90, 110), linetype = "dashed", colour = "grey40") +
      scale_fill_manual(values = c(weight = "#3d5a40", number = "#c58b3c", iri = "#5b7fa6"), name = NULL) + labs(x = "Sum of the diet (%)", y = NULL) +
      theme_bw(base_size = 13) + theme(plot.background = element_rect(fill = "white", colour = NA), legend.position = "bottom") })
  output$code_hits <- renderTable({ q <- .dm_norm(input$code_q); r <- rv$ref; if (!nzchar(q) || is.null(r)) return(NULL)
    a <- r$taxa[grepl(q, n_valid, fixed = TRUE) | grepl(q, n_old, fixed = TRUE), .(code = Valid_code, name = valid_name, family = Family)][1:min(.N, 12)]
    g <- if (nrow(r$groups)) r$groups[grepl(q, tolower(paste(Group_name, Description.and.examples)), fixed = FALSE), .(code = Group_code, name = Group_name, family = "group")] else NULL
    rbind(a, g, fill = TRUE) })
  ## --- export ---
  .x_rows <- function(r) { if (!nrow(r)) return(r)
    r <- r[status %in% input$x_status]; if (isTRUE(input$x_sub)) r <- r[!is_subtotal %in% TRUE]; if (isTRUE(input$x_err)) r <- r[severity != "error"]; r }
  xr <- reactive(.x_rows(recs()))
  .de <- function(r, st, meta) dm_data_entry(r, st, meta, if (is.null(rv$ref)) DM_COLUMNS else rv$ref$columns)
  output$x_info <- renderUI(.help(sprintf("%d of %d records will be exported.", nrow(xr()), nrow(recs()))))
  output$x_prev <- DT::renderDT({ r <- xr(); if (!nrow(r)) return(NULL)
    DT::datatable(.de(r, rv$state$study, .meta()), rownames = FALSE, options = list(scrollX = TRUE, pageLength = 10, dom = "tip")) })
  .ref_row <- function(m) data.table(`References inserted in the database` = m$reference, Publication_year = m$year, DOI_URL = m$url, Added_by = paste0(m$person, " (DietMiner)"))
  .file_base <- function() gsub("[^A-Za-z0-9]+", "_", sub("\\.pdf$", "", rv$state$meta$file %||% "source"))
  output$dl_xlsx <- downloadHandler(function() paste0("DATA_ENTRY_", .file_base(), ".xlsx"), function(file) {
    m <- .meta(); r <- xr(); dm_export_xlsx(file, .de(r, rv$state$study, m), dm_new_codes(r), .ref_row(m), rv$state$log %||% data.table()) })
  output$dl_csv <- downloadHandler(function() paste0("DATA_ENTRY_", .file_base(), ".csv"), function(file)
    fwrite(.de(xr(), rv$state$study, .meta()), file, sep = ";", dec = ","))
  output$dl_all <- downloadHandler(function() paste0("DATA_ENTRY_all_sources_", format(Sys.Date(), "%Y%m%d"), ".xlsx"), function(file) {
    parts <- lapply(list.dirs(LIB_DIR, recursive = FALSE), function(d) { s <- dm_load(d); if (is.null(s) || !nrow(s$records %||% data.table())) return(NULL)
      r <- s$records[status == "accepted" & !is_subtotal %in% TRUE & severity != "error"]; if (!nrow(r)) return(NULL)
      m <- modifyList(s$meta %||% list(), list(curator = input$curator))
      list(de = .de(r, s$study, m), nc = dm_new_codes(r), ref = .ref_row(m), log = cbind(source = basename(d), s$log)) })
    parts <- Filter(Negate(is.null), parts)
    dm_export_xlsx(file, rbindlist(lapply(parts, `[[`, "de"), fill = TRUE), unique(rbindlist(lapply(parts, `[[`, "nc"), fill = TRUE), by = "Valid_code"),
                   rbindlist(lapply(parts, `[[`, "ref"), fill = TRUE), rbindlist(lapply(parts, `[[`, "log"), fill = TRUE)) })
}

shinyApp(ui, server)
