## EwE tool suite - DietMiner. This file: DietMiner/app.R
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
##   2 Find      new sources from trustworthy indexes (OpenAlex, Crossref,
##               Scopus with a key, Semantic Scholar; Google Scholar opened in
##               the browser, its exports imported), scored, screened, and
##               open-access PDFs added to the library
##   3 Documents   the metaweb template; the library of sources (one folder
##               each, kept between sessions); add PDFs; the reference
##   3 Extract   engine: Claude API (best on tables, scans and old
##               languages; the pages are sent to Anthropic) or a local
##               model with Ollama (nothing leaves the computer); pages
##   4 Validate  records with their checks and codes, the page beside the
##               selected record, accept / reject / edit, second reading
##   5 Export    DATA_ENTRY rows (template columns), new taxonomic codes,
##               reference row and the extraction log (.xlsx, .csv)
##
## Start it from R in the repository folder:  shiny::runApp("DietMiner")
## The library is kept in <out_dir>/dietminer/ (or ~/DietMiner).
## =================================================================

suppressPackageStartupMessages({ library(shiny); library(data.table); library(ggplot2) })
options(shiny.maxRequestSize = 1024 * 1024^2)   # uploads up to 1 GB (PDFs, the .accdb); Shiny allows only 5 MB by default
.find_repo <- function(d = getwd()) { for (i in 1:5) { if (file.exists(file.path(d, "WMed-EwEbuilder", "wmed_paths.R"))) return(d); d <- dirname(d) }; NA_character_ }
.app_dir <- getwd(); .repo <- .find_repo()
source(file.path(.app_dir, "lib_dietminer.R"))
source(file.path(dirname(.app_dir), "shared", "suite_style.R"))   # the look of the EwE tool suite (shared/suite_style.R)
source(file.path(dirname(.app_dir), "shared", "figure_style.R"))  # wm_theme(): the shared figure style
renderPlot <- wm_render_plot   # every plot on the page in the shared style (shared/figure_style.R)
.root <- if (is.na(.repo)) dirname(.app_dir) else .repo
out_dir <- tryCatch({ source(file.path(.repo, "WMed-EwEbuilder", "wmed_paths.R")); wmed_set_paths(git_dir = .repo, quiet = TRUE); get("out_dir", envir = .GlobalEnv) },
                    error = function(e) NA_character_)
LIB_DIR <- if (is.null(out_dir) || is.na(out_dir)) path.expand("~/DietMiner") else file.path(out_dir, "dietminer")
## extraction contexts: the versions that come with DietMiner, and your own (LIB_DIR/contexts)
CTX_DIRS <- c(file.path(.repo, "DietMiner", "context"), file.path(LIB_DIR, "contexts"))
.ctx_choices <- function() { f <- dm_context_files(CTX_DIRS); stats::setNames(f, paste0(sub("\\.md$", "", basename(f)), ifelse(startsWith(f, CTX_DIRS[2]), "  (yours)", ""))) }
dir.create(LIB_DIR, recursive = TRUE, showWarnings = FALSE)
SETTINGS <- file.path(LIB_DIR, "settings.json")       # template path and names only - never the API key
.settings <- function() if (file.exists(SETTINGS)) jsonlite::read_json(SETTINGS) else list()
.save_settings <- function(...) { s <- modifyList(.settings(), list(...)); jsonlite::write_json(s, SETTINGS, auto_unbox = TRUE, pretty = TRUE) }

.card <- function(title, ..., step = NULL, icon = NULL) suite_card(title, ..., step = step, icon = icon)
.help <- function(...) tags$div(class = "text-muted small mb-2", ...)
.nav_style <- if (exists("navbar_options", asNamespace("bslib"))) list(navbar_options = bslib::navbar_options(bg = SUITE_PALETTE$dietminer[["dark"]], theme = "dark")) else
  list(bg = SUITE_PALETTE$dietminer[["dark"]], inverse = TRUE)
SHOW_COLS <- c("rec_id", "status", "severity", "flags", "predator_as_written", "predator_code", "prey_as_written", "prey_english", "prey_scientific",
               "prey_code", "prey_match", "is_subtotal", "weight", "number", "frequency", "iri", "volume", "sia_mean", "presence", "predator_number",
               "page", "table", "confidence", "found_on_page", "verdict", "verdict_note", "curator_note")
EDITABLE <- c("predator_code", "prey_scientific", "prey_code", "weight", "number", "frequency", "iri", "volume", "sia_mean", "presence", "predator_number", "page", "curator_note")

ui <- do.call(bslib::page_navbar, c(.nav_style, list(
  title = suite_brand("dietminer"), window_title = "DietMiner", id = "nav", fillable = FALSE, theme = suite_theme("dietminer"),
  header = tagList(suite_page_parts("dietminer", .root, "Diets of marine organisms from the scientific and grey literature, into the trophic database"), tags$head(tags$style(HTML("
    .dm-page img{max-width:100%;border:1px solid #ccc} .dataTables_wrapper{font-size:12.5px}
    .dm-ev{font-family:monospace;background:#f6f6f2;padding:6px;border-radius:4px;white-space:pre-wrap}
    .sev-error{background:#f8d7da!important} .sev-warn{background:#fff3cd!important}
    .dm-guide{background:#f3f8f7;border:1px solid #cfe3df;border-radius:8px;padding:10px 14px;margin:8px 0 12px}
    .dm-steps{display:flex;flex-wrap:wrap;gap:6px;margin-bottom:8px}
    .dm-step{padding:3px 10px;border-radius:14px;font-size:13px;background:#e9ecef;color:#555}
    .dm-step.done{background:#d7eee3;color:#1e6b45} .dm-step.now{background:#1f7a6d;color:#fff;font-weight:600}
    .dm-next{font-size:15px}"))), uiOutput("guide")),

  bslib::nav_panel(suite_tab("1", "Database"), value = "1 Database",
    bslib::layout_columns(col_widths = c(5, 7),
      .card("Diet database", step = "1", icon = "\U0001f5c2\ufe0f",
        .help("The group's diet database: the Access file (.accdb / .mdb; needs mdbtools on macOS and Linux, the Access driver on Windows) or a folder with its tables exported as CSV ",
              "(Species_data, Region, Diet_method, Collecting_data_codes, Diets_data). DietMiner takes the species codes, regions, method and life-stage codes, ",
              "the columns of Diets_data and the references already in it. The metaweb Excel template (data_entry_metaweb.xlsx) also works. ",
              "The database is read on this computer only."),
        textInput("tpl_path", "Path to the database (.accdb), its CSV folder, or the metaweb .xlsx", value = .settings()$template %||% "", width = "100%"),
        fileInput("tpl_up", NULL, accept = c(".accdb", ".mdb", ".xlsx"), buttonLabel = "or upload it", width = "100%"),
        uiOutput("tpl_info"),
        textInput("person", "Person adding data", value = .settings()$person %||% "", width = "100%")),
      .card("What is in it", step = "1", icon = "\U0001f4ca", uiOutput("db_sum"),
        .help("Predators of the database, the ones with fewest references first: select some and search for new papers on them."),
        fluidRow(column(6, checkboxInput("db_thin", "Only predators with 2 references or fewer", FALSE)),
                 column(6, actionButton("db_search", "Search for papers on the selected predators \u2192", class = "btn-primary w-100"))),
        DT::DTOutput("db_pred")))),

  bslib::nav_panel(suite_tab("2", "Find"), value = "2 Find",
    bslib::layout_columns(col_widths = c(5, 7),
      .card("Search", step = "2", icon = "\U0001f50e",
        .help("Searches bibliographic indexes for papers, theses and reports with diet data. Words of one box are joined with OR, the boxes with AND."),
        textInput("s_pred", "Predators (scientific and common names, any language; comma separated; empty = any)", width = "100%",
                  placeholder = "e.g. Merluccius merluccius, hake, merluza, nasello, merlu"),
        textAreaInput("s_diet", "Diet words", paste(DM_DIET_TERMS, collapse = ", "), rows = 3, width = "100%"),
        textAreaInput("s_region", "Region words", paste(DM_REGION_TERMS, collapse = ", "), rows = 2, width = "100%"),
        fluidRow(column(4, numericInput("s_y0", "From", 1950, width = "100%")), column(4, numericInput("s_y1", "To", as.integer(format(Sys.Date(), "%Y")), width = "100%")),
                 column(4, numericInput("s_n", "Results per index", 200, min = 10, max = 2000, width = "100%"))),
        checkboxGroupInput("s_idx", "Indexes", c("OpenAlex" = "openalex", "Crossref" = "crossref", "Semantic Scholar" = "semantic", "Scopus" = "scopus"),
                           selected = c("openalex", "crossref"), inline = TRUE),
        conditionalPanel("input.s_idx.indexOf('scopus') > -1",
          passwordInput("s_scopus", "Scopus API key (empty = SCOPUS_API_KEY of the environment; kept in memory only)", width = "100%"),
          .help("Free key at dev.elsevier.com; Scopus answers only from your institution's network (or with an institutional token, SCOPUS_INSTTOKEN).")),
        textInput("s_email", "Your e-mail (OpenAlex and Crossref answer faster to identified users; optional)", value = .settings()$email %||% "", width = "100%"),
        actionButton("s_go", "Search", class = "btn-success"), uiOutput("s_scholar", inline = TRUE),
        tags$hr(),
        tags$h6("Import from Google Scholar, Scopus, Web of Science..."),
        .help("Google Scholar cannot be searched automatically: run the search there (button above), or in Scopus / Web of Science, export the results (CSV with a DOI column, or Publish or Perish CSV), and import them; or paste DOIs."),
        fileInput("s_file", NULL, accept = c(".csv", ".txt", ".ris", ".bib"), buttonLabel = "Export file", width = "100%"),
        textAreaInput("s_dois", "DOIs (one per line)", rows = 3, width = "100%"),
        actionButton("s_import", "Look them up")),
      .card("Results", step = "2", icon = "\U0001f4da", uiOutput("s_info"),
        fluidRow(column(12,
          actionButton("s_inc", "Include selected"), actionButton("s_exc", "Exclude selected", class = "ms-1"),
          actionButton("s_add", "Add open-access PDFs of selected to the library", class = "btn-primary ms-1"),
          downloadButton("s_dl", "Results (.csv)", class = "ms-1"))),
        selectInput("s_show", NULL, c("To screen (not in the database)" = "new", "Included" = "include", "Excluded" = "exclude", "Already in the database" = "in_db", "All" = "all"), width = "300px"),
        DT::DTOutput("s_tbl"), uiOutput("s_abs"))),
    .card("Papers to get (included, not open access)", step = "2", icon = "\U0001f512",
      .help("Included works with no open-access PDF and not yet in the library. Get each one legally: ",
            tags$b("Open with CSIC access"), " (from a CSIC centre, or anywhere with the CSIC Lean Library browser extension and your own CSIC login), save the PDF in your PDFs folder and add the folder in 3 Documents. ",
            "What CSIC does not subscribe to: ask the ICM library for it (SURAD document delivery) with the list below, or write to the authors."),
      uiOutput("g_info"),
      fluidRow(column(12,
        actionButton("g_got", "Mark: got it"), actionButton("g_req", "Mark: requested", class = "ms-1"),
        actionButton("g_na", "Mark: not available", class = "ms-1"), actionButton("g_reset", "Mark: to get", class = "ms-1"),
        downloadButton("g_surad", "List for the library / SURAD (.csv)", class = "ms-1"),
        actionButton("g_mail", "E-mail to the author", class = "ms-1"))),
      selectInput("g_show", NULL, c("To get" = "to get", "Requested" = "requested", "Not available" = "not available", "Got it" = "got it", "All" = "all"), width = "300px"),
      DT::DTOutput("g_tbl"))),

  bslib::nav_panel(suite_tab("3", "Documents"), value = "3 Documents",
    bslib::layout_columns(col_widths = c(12),
      .card("Library", step = "3", icon = "\U0001f4c1",
        .help("Each source has its own folder in ", tags$code(LIB_DIR), " with the PDF, every answer of the model (raw/*.json) and the records as you leave them."),
        fileInput("pdf_up", "Add PDF(s)", multiple = TRUE, accept = ".pdf", width = "100%"),
        fluidRow(column(8, textInput("pdf_dir", "or a folder of downloaded PDFs", value = .settings()$pdf_dir %||% "", width = "100%",
                                     placeholder = "e.g. ~/pCloud Drive/EwE Western Med 2026/DietMiner PDFs")),
                 column(4, actionButton("pdf_dir_go", "Add the new PDFs of this folder", class = "mt-4 w-100"))),
        .help("Only PDFs not yet in the library are added (same file = same content). A PDF whose DOI matches a paper in 'Papers to get' takes its reference and is marked 'got it'."),
        .help("Select one document to open it, or several to work on them as a batch. 'Check against the database' reads the first pages of each PDF (DOI, title) and marks the ones already in the diet database, so they are not extracted twice."),
        fluidRow(column(3, selectInput("lib_show", NULL, c("All documents" = "all", "To extract" = "to extract", "To validate" = "to validate",
                                                           "Validated" = "validated", "Added to the database" = "added", "Already in the database" = "in_db"), width = "100%")),
                 column(9, tags$div(
                   actionButton("lib_check", "Check selected against the database"),
                   actionButton("lib_batch", "Extract selected (batch)", class = "btn-success ms-1"),
                   checkboxInput("lib_batch_all", "also those already in the database", FALSE)))),
        DT::DTOutput("lib_tbl"),
        fluidRow(column(6, actionButton("open_src", "Open the selected document", class = "btn-primary mt-2")),
                 column(6, tags$div(class = "mt-2", textOutput("cur_src", inline = TRUE)))))),
    .card("Reference of the open source", step = "3", icon = "\U0001f3f7\ufe0f",
      fluidRow(column(8, textAreaInput("m_reference", "Reference (full citation)", rows = 2, width = "100%")),
               column(2, numericInput("m_year", "Year of publication", NA, width = "100%")),
               column(2, textInput("m_url", "DOI or URL", width = "100%"))),
      fluidRow(column(4, selectInput("m_r0", "Region", choices = "", width = "100%")),
               column(4, selectInput("m_r1", "Region_1 (Notarbartolo)", choices = "", width = "100%")),
               column(4, selectInput("m_r2", "Region_2 (MSFD)", choices = "", width = "100%"))),
      .help("Reference, year and DOI are filled from the source after the extraction when empty. Pick the region from the template's list."),
      actionButton("save_meta", "Save"))),

  bslib::nav_panel(suite_tab("4", "Extract"), value = "4 Extract",
    bslib::layout_columns(col_widths = c(5, 7),
      .card("Engine", step = "4", icon = "\U0001f916",
        radioButtons("engine", NULL, c("Claude API" = "claude", "Local model (Ollama)" = "ollama"), inline = TRUE),
        conditionalPanel("input.engine == 'claude'",
          selectInput("cl_model", "Model", DM_CLAUDE_MODELS, width = "100%"),
          uiOutput("key_status"),
          passwordInput("cl_key", "Your own API key (only if none is saved on this computer)", width = "100%"),
          fluidRow(column(6, actionButton("key_save", "Save my key on this computer", class = "w-100")),
                   column(6, actionButton("key_forget", "Remove my key from this computer", class = "w-100"))),
          .help("Each person uses their own key (see About: keys for the group); never share one. 'Save' writes it to ~/.Renviron in your home folder only, not to the project, the library or pCloud, so DietMiner finds it next time."),
          .help("Reads the PDF pages themselves (text, tables, scans, figures). The pages are sent to Anthropic: use the local model for sources that must not leave the computer.")),
        conditionalPanel("input.engine == 'ollama'",
          textInput("ol_url", "Ollama address", "http://localhost:11434", width = "100%"),
          fluidRow(column(8, selectInput("ol_model", "Model", choices = character(0), width = "100%")), column(4, actionButton("ol_list", "List models", class = "mt-4"))),
          radioButtons("ol_img", "Page images", c("Scanned pages only" = "auto", "Always" = "always", "Never (text only)" = "never"), inline = TRUE),
          .help("Nothing leaves the computer. Scanned pages need a vision model (e.g. qwen2.5vl, llama3.2-vision, gemma3); expect weaker readings of old tables than the Claude API - the checks and the second reading matter more here.")),
        textInput("pages", "Pages (empty = all; e.g. 3-9, 12)", width = "100%"),
        numericInput("chunk", "Pages per request", 8, min = 1, max = 40, width = "100%"),
        selectInput("ctx", "Instructions (extraction context)", choices = .ctx_choices(), selected = tail(.ctx_choices(), 1), width = "100%"),
        textAreaInput("extra", "Notes for the model (optional)", rows = 2, width = "100%",
                      placeholder = "e.g. Table 2 gives %W per size class; prey names in Catalan"),
        actionButton("go", "Extract", class = "btn-success"), actionButton("verify", "Second reading", class = "ms-2"),
        .help(class = "mt-2", "Second reading: the model checks each record against its page and says agree / wrong / unsure (column verdict).")),
      .card("Extraction log", step = "4", icon = "\U0001f9fe", tableOutput("log_tbl"), uiOutput("study_box")))),

  bslib::nav_panel(suite_tab("5", "Validate"), value = "5 Validate",
    bslib::layout_columns(col_widths = c(12),
      .card("Checks", step = "5", icon = "\u2705",
        fluidRow(column(7, selectInput("v_doc", "Document", choices = character(0), width = "100%")),
                 column(5, actionButton("v_next", "Next document to validate \u2192", class = "mt-4"))),
        uiOutput("val_summary"),
        fluidRow(column(3, selectInput("f_sev", "Show", c("All" = "all", "Errors" = "error", "Warnings" = "warn", "OK" = "ok", "Pending" = "pending"), width = "100%")),
                 column(9, tags$div(class = "mt-4",
                   actionButton("acc", "Accept selected"), actionButton("rej", "Reject selected", class = "ms-1"),
                   actionButton("acc_ok", "Accept all without errors (not subtotals)", class = "ms-1"), actionButton("reval", "Check again", class = "ms-1"),
                   actionButton("undo", "Back to pending", class = "ms-1")))),
        .help("Click a row to see its page and evidence. Double-click a cell to edit (codes, values, page, note); an edited code is kept as the curator's. Errors must be fixed or the record rejected before export."),
        DT::DTOutput("rec_tbl"))),
    bslib::layout_columns(col_widths = c(6, 6),
      .card("Page of the selected record", step = "5", icon = "\U0001f4c4", uiOutput("ev_box"), uiOutput("page_img")),
      .card("Diets: sum of each table (subtotal rows left out)", step = "5", icon = "\U0001f4ca", uiOutput("sum_plot_ui"),
        .help("Each bar is one diet (predator subgroup x table); %W, %N and %IRI should reach about 100 when the table is complete."),
        textInput("code_q", "Find a code in the template", placeholder = "e.g. Merluccius, Nephrops, detritus", width = "100%"),
        tableOutput("code_hits"))),
    .card("Compare with the answer key", step = "5", icon = "\U0001f3af",
      .help("Test DietMiner on a source whose records are already known: load its answer key (a table in the DATA_ENTRY columns with a Reference column; try DietMiner/example: example_diet_paper.pdf and example_answer_key.xlsx) and pick the same reference. Records are paired on predator and prey codes (then prey genus) and the closest value."),
      fluidRow(column(4, fileInput("bm_file", NULL, accept = c(".xlsx", ".csv"), buttonLabel = "Answer key", width = "100%")),
               column(5, selectInput("bm_ref", NULL, choices = character(0), width = "100%")),
               column(3, checkboxInput("bm_acc", "Accepted records only", FALSE), actionButton("bm_go", "Compare", class = "btn-primary"))),
      fluidRow(column(4, uiOutput("bm_sum")), column(8, DT::DTOutput("bm_det"), downloadButton("bm_dl", "Comparison (.csv)", class = "mt-2")))),
    .card("Compare contexts", step = "5", icon = "\U0001f9ea",
      .help("The instructions sent with the pages control how well they are read. Edit a copy of a context, save it under a new name, and compare the versions on the answer key above: each version reads the open source with the same model and pages, and is scored by the records it finds (recall), the records it reads that are in the key (precision) and the values within 5 points. Change one thing at a time. Each reading is kept, so a version is paid for once; on the Claude API each version costs a full reading of the source."),
      fluidRow(column(7, selectInput("ctx_edit_from", "Start from", choices = .ctx_choices(), selected = tail(.ctx_choices(), 1), width = "100%")),
               column(5, textInput("ctx_new_name", "Save as (new name)", placeholder = "e.g. extraction_context_v3_subtotals", width = "100%"))),
      textAreaInput("ctx_text", NULL, rows = 14, width = "100%"),
      actionButton("ctx_save", "Save this version", class = "btn-sm"),
      tags$hr(),
      fluidRow(column(8, selectizeInput("ctx_cmp", "Versions to compare", choices = .ctx_choices(), multiple = TRUE, width = "100%")),
               column(4, actionButton("ctx_go", "Compare on the answer key", class = "btn-primary mt-4"))),
      DT::DTOutput("ctx_tbl"), plotOutput("ctx_plot", height = "260px"))),

  bslib::nav_panel(suite_tab("6", "Add to database"), value = "6 Add to database",
    .card("Records to export", step = "6", icon = "\U0001f4e4",
      fluidRow(column(4, checkboxGroupInput("x_status", "Status", c("accepted", "pending"), selected = "accepted")),
               column(4, checkboxInput("x_sub", "Leave out subtotal rows", TRUE), checkboxInput("x_err", "Leave out records with errors", TRUE)),
               column(4, textInput("curator", "Person correcting data", width = "100%"))),
      uiOutput("x_info"),
      downloadButton("dl_xlsx", "DATA_ENTRY workbook (.xlsx)"), downloadButton("dl_csv", "DATA_ENTRY rows (.csv)", class = "ms-1"),
      downloadButton("dl_all", "All sources: accepted records (.xlsx)", class = "ms-1"),
      downloadButton("dl_all_csv", "All sources: accepted records (.csv)", class = "ms-1"),
      tags$hr(), tags$h6("Add to the diet database"),
      .help("Adds the accepted records of every source in the library (no subtotals, no errors) to Diets_data of the database given in 3 Documents, with new IDs after the last one. References already in the database are left out, so a source is never added twice. A dated copy of Diets_data is kept in backups/ first. Works with the CSV folder or the .sqlite copy; for the Access file, download the rows and append them in Access."),
      actionButton("db_add", "Add accepted records to the database", class = "btn-primary"),
      downloadButton("dl_db_rows", "Rows to add to Diets_data (.csv)", class = "ms-1"),
      .help(class = "mt-2", "The workbook has the rows in the template's columns and order (Diets_data of the diet database, or DATA_ENTRY of the metaweb template), New_taxonomic_codes (names not in the template, with proposed codes to check in WoRMS), the Reference_list row, DietMiner_details (every field of each row, also %N, %IRI, page and evidence, which Diets_data has no column for) and the extraction log. CSV: separator ';', decimal ','."),
      DT::DTOutput("x_prev"))),

  bslib::nav_panel("About", .card("How DietMiner works", icon = "\u2139\ufe0f",
    tags$p(tags$strong("The flow: "), "1 Database: what the diet database already holds, and where it is thin. 2 Find: search the indexes for new papers; the ones already in the database are flagged and left out of screening. ",
           "3 Documents: the PDFs (downloaded or your own folder), checked against the database before reading them; open one, or select several for a batch. ",
           "4 Extract: AI reads the diet tables. 5 Validate: check every record against its page, document by document. 6 Add to database: the accepted records go into Diets_data (references already in it are never added twice)."),
    tags$ol(
      tags$li("New sources come from bibliographic indexes (OpenAlex, Crossref, Semantic Scholar, Scopus with a key) or from DOIs and exports of Google Scholar, Scopus or Web of Science; retracted works are left out and each work shows if it is a peer-reviewed journal paper, in DOAJ, cited, and already in the database."),
      tags$li("A source is read in chunks of pages. The model returns the study (reference, method, years, place) and one record per predator subgroup x prey x table, with the names as printed, their English and scientific names, the values as printed, the page, the table and the row copied verbatim."),
      tags$li("Names become the template's codes: scientific name, old name, genus, or a non-taxonomic group (detritus, unidentified fish, plastic...). Names not in the template get a proposed code in its style (Genu_spe) and go to New_taxonomic_codes."),
      tags$li("Checks: values in range (0-100 %, SIA 0-1), each diet's %W, %N and %IRI summing to about 100 (subtotal rows left out), stomachs a positive whole number, years before publication, places in the Mediterranean, codes of the template's lists (method, life stage, season, month), duplicates, low-confidence and figure readings, and for PDFs with text that each value is printed on its page."),
      tags$li("Second reading: the model checks every record against its page again."),
      tags$li("Nothing is exported until a curator accepts it. Every answer of the model is kept (raw/*.json) with the engine, model, date and prompt version, and the comments of each row say where it came from.")),
    tags$p(tags$strong("Privacy: "), "with the Claude API the pages are sent to Anthropic for processing; with Ollama everything stays on the computer. The API key is never written to the project, the library or pCloud; only, if you choose, to ~/.Renviron in your own home folder."),
    tags$h6("Keys for the group (nobody shares a key)"),
    tags$ol(
      tags$li("The group has one Anthropic organization (console.anthropic.com), run by its administrator, who pays the bill and invites each member by e-mail."),
      tags$li("Each member accepts the invitation, opens API keys in the console and creates a key of their own (name it e.g. 'DietMiner - your name')."),
      tags$li("In DietMiner > 4 Extract the member pastes that key and clicks 'Save my key on this computer'. It is kept in ~/.Renviron on that computer only and used from then on."),
      tags$li("Never send a key by e-mail or chat, and never put it in the project or pCloud. When someone leaves, the administrator disables their key in the console; nobody else is affected."),
      tags$li("No key at all: choose 'Local model (Ollama)' in 4 Extract (install ollama.com and a vision model, e.g. ollama pull qwen2.5vl). Nothing leaves the computer; readings of old tables are weaker, so check them well in 5 Validate."))))
)))

server <- function(input, output, session) {
  rv <- reactiveValues(ref = NULL, src = NULL, dir = NULL, state = NULL, tick = 0, page = NULL)
  ## --- 1 Database -----------------------------------------------------------
  dbo <- reactive({ r <- rv$ref; if (is.null(r) || !identical(r$format, "database")) return(NULL); dm_db_overview(r) })
  output$db_sum <- renderUI({ r <- rv$ref
    if (is.null(r)) return(.help("Give the diet database on the left."))
    if (!identical(r$format, "database")) return(.help("A metaweb template holds no records: give the diet database (Access file or its CSV folder) to see what it covers."))
    o <- dbo(); if (is.null(o)) return(.help("No Diets_data records found."))
    tags$p(sprintf("%s records from %s references: %s predators, %s prey, sampling years %s-%s.", format(o$records, big.mark = ","), format(o$references, big.mark = ","),
                   format(o$predators, big.mark = ","), format(o$prey, big.mark = ","), o$years[1], o$years[2])) })
  dbp <- reactive({ o <- dbo(); if (is.null(o)) return(data.table()); x <- o$per_predator; if (isTRUE(input$db_thin)) x <- x[references <= 2]; x })
  output$db_pred <- DT::renderDT({ x <- dbp(); if (!nrow(x)) return(NULL)
    DT::datatable(x, rownames = FALSE, selection = "multiple", options = list(pageLength = 12, scrollX = TRUE, dom = "ftip")) })
  observeEvent(input$db_search, { i <- input$db_pred_rows_selected; x <- dbp()
    if (!length(i)) return(showNotification("Select predators in the table first.", type = "warning"))
    w <- x[i]; nm <- unique(na.omit(c(w$predator, w$common))); nm <- nm[nzchar(nm)]
    updateTextInput(session, "s_pred", value = paste(nm, collapse = ", ")); .go_tab("2 Find")
    showNotification("Predators filled in: choose the indexes and click Search.", duration = 8) })
  ## --- 2 Find ---------------------------------------------------------------
  SEARCH_DIR <- file.path(LIB_DIR, "search"); dir.create(SEARCH_DIR, showWarnings = FALSE)
  .scr_file <- file.path(SEARCH_DIR, "screening.csv")
  .scr <- function() if (file.exists(.scr_file)) fread(.scr_file, sep = ";", colClasses = "character") else data.table(item = character(0), decision = character(0), date = character(0))
  .terms <- function(x) { v <- trimws(strsplit(x %||% "", ",")[[1]]); v[nzchar(v)] }
  sres <- reactiveVal(if (file.exists(file.path(SEARCH_DIR, "last_results.rds"))) readRDS(file.path(SEARCH_DIR, "last_results.rds")) else data.table())
  stick <- reactiveVal(0)
  ## papers to get: included works without an open-access PDF
  .acc_file <- file.path(SEARCH_DIR, "access.csv")
  .acc <- function() if (file.exists(.acc_file)) fread(.acc_file, sep = ";", colClasses = "character") else data.table(item = character(0), access = character(0), date = character(0))
  .set_acc <- function(items, value) { a <- .acc(); a <- rbind(a[!item %in% items], data.table(item = items, access = value, date = format(Sys.Date())))
    fwrite(a, .acc_file, sep = ";"); stick(stick() + 1) }
  .known <- function() {
    m <- lapply(list.dirs(LIB_DIR, recursive = FALSE), function(d) dm_load(d)$meta)
    list(dois = unlist(lapply(m, function(x) x$doi %||% NA)), titles = unlist(lapply(m, function(x) x$title %||% x$reference %||% NA)))
  }
  .db_refs <- function() if (!is.null(rv$ref$references)) rv$ref$references else if (nzchar(input$tpl_path %||% "") && file.exists(path.expand(input$tpl_path))) dm_known_references(path.expand(input$tpl_path)) else character(0)
  .finish <- function(res) {
    k <- .known(); x <- dm_merge_results(res, .terms(input$s_pred), k$dois, k$titles)
    if (nrow(x)) x[, item := ifelse(!is.na(doi), doi, .dm_ntitle(title))]
    if (nrow(x)) x[, c("in_database", "db_reference") := dm_in_database(title, doi, .db_refs())]
    saveRDS(x, file.path(SEARCH_DIR, "last_results.rds")); sres(x)
  }
  observeEvent(input$s_go, {
    if (!length(input$s_idx)) return(showNotification("Choose at least one index.", type = "warning"))
    .save_settings(email = input$s_email)
    yrs <- c(input$s_y0, input$s_y1); pred <- .terms(input$s_pred); diet <- .terms(input$s_diet); reg <- .terms(input$s_region)
    q <- dm_query(pred, diet, reg); words <- paste(c(pred[1:min(2, length(pred))], "diet", "stomach contents", "Mediterranean"), collapse = " ")
    res <- list(); errs <- character(0)
    withProgress(message = "Searching", value = 0, {
      for (ix in input$s_idx) {
        incProgress(1 / length(input$s_idx), detail = ix)
        r <- tryCatch(switch(ix,
          openalex = dm_search_openalex(q, yrs, input$s_n, input$s_email),
          crossref = dm_search_crossref(words, yrs, input$s_n, input$s_email),
          semantic = dm_search_semantic(words, yrs, min(100, input$s_n)),
          scopus = dm_search_scopus(diet, reg, pred, yrs, input$s_n, if (nzchar(input$s_scopus)) input$s_scopus else Sys.getenv("SCOPUS_API_KEY", Sys.getenv("ELSEVIER_API_KEY")))),
          error = function(e) { errs <<- c(errs, paste0(ix, ": ", conditionMessage(e))); NULL })
        if (!is.null(r) && nrow(r)) res[[ix]] <- r
      }
    })
    .finish(res)
    showNotification(sprintf("%d works found (%s).%s", nrow(sres()), paste(sprintf("%s %d", names(res), vapply(res, nrow, 1L)), collapse = ", "),
                             if (length(errs)) paste0(" Not answered: ", paste(errs, collapse = "; ")) else ""), type = if (length(errs)) "warning" else "message", duration = 12)
  })
  output$s_scholar <- renderUI({
    pred <- .terms(input$s_pred); q <- paste(c(if (length(pred)) paste0("(", paste(.dm_q(pred), collapse = " OR "), ")"),
                                              "(diet OR \"stomach contents\" OR \"feeding habits\")", "Mediterranean"), collapse = " ")
    tags$a(class = "btn btn-outline-secondary ms-1", target = "_blank",
           href = paste0("https://scholar.google.com/scholar?q=", utils::URLencode(q, reserved = TRUE), "&as_ylo=", input$s_y0, "&as_yhi=", input$s_y1),
           "Open the search in Google Scholar")
  })
  observeEvent(input$s_import, {
    d <- c(.dm_doi(strsplit(input$s_dois %||% "", "[[:space:],;]+")[[1]]), if (!is.null(input$s_file)) dm_dois_from_file(input$s_file$datapath))
    d <- unique(na.omit(d[grepl("^10\\.", d)])); if (!length(d)) return(showNotification("No DOIs found.", type = "warning"))
    r <- withProgress(message = "Looking up the DOIs", value = 0.5, tryCatch(dm_lookup_dois(d, input$s_email), error = function(e) { showNotification(conditionMessage(e), type = "error"); data.table() }))
    old <- sres(); .finish(c(if (nrow(old)) list(old[, !intersect(names(old), c("diet_terms", "region_terms", "predator_terms", "score", "trust", "in_library", "item", "in_database", "db_reference")), with = FALSE]), list(r)))
    showNotification(sprintf("%d of %d DOIs found in OpenAlex.", nrow(r), length(d)))
  })
  sview <- reactive({ stick(); x <- copy(sres()); if (!nrow(x)) return(x)
    sc <- .scr(); x[, decision := sc$decision[match(item, sc$item)]]; x[is.na(decision), decision := "new"]
    if (!"in_database" %in% names(x)) x[, c("in_database", "db_reference") := dm_in_database(title, doi, .db_refs())]
    if (input$s_show == "in_db") x <- x[in_database %in% TRUE] else if (input$s_show == "new") x <- x[decision == "new" & !in_database %in% TRUE]
    else if (input$s_show != "all") x <- x[decision == input$s_show]; x })
  output$s_info <- renderUI({ x <- sres(); if (!nrow(x)) return(.help("No results yet."))
    .help(sprintf("%d works (retracted ones left out): %d peer-reviewed journal, %d open access, %d already in the library, %d already in the diet database (left out of 'To screen'). Sorted by score: diet words x2 (up to 3), region words (up to 2), predator names x2 (up to 2), abstract available 0.5.",
                  nrow(x), sum(x$trust == "peer-reviewed journal"), sum(x$open_access %in% TRUE), sum(x$in_library), sum(x$in_database %in% TRUE))) })
  output$s_tbl <- DT::renderDT({ x <- sview(); if (!nrow(x)) return(NULL)
    v <- x[, .(decision, score, year, title = sprintf('<a href="%s" target="_blank">%s</a>', ifelse(is.na(landing_url), paste0("https://doi.org/", doi), landing_url), htmltools::htmlEscape(title)),
               authors, journal, trust, doaj = ifelse(in_doaj, "yes", ""), cited_by, open_pdf = ifelse(is.na(pdf_url), "", "yes"), in_library = ifelse(in_library, "yes", ""), in_database = ifelse(in_database %in% TRUE, "yes", ""), found_in)]
    DT::datatable(v, escape = setdiff(seq_along(v), 4), rownames = FALSE, selection = "multiple", options = list(pageLength = 15, scrollX = TRUE, dom = "ftip")) })
  output$s_abs <- renderUI({ i <- input$s_tbl_rows_selected; x <- sview(); if (!length(i) || !nrow(x)) return(NULL); w <- x[i[length(i)]]
    tags$div(class = "mt-2", tags$b(w$title), tags$div(class = "small text-muted", paste(w$authors, w$year, w$journal, if (!is.na(w$doi)) paste0("doi:", w$doi) else "", sep = " | ")),
             tags$div(class = "dm-ev mt-1", if (is.na(w$abstract)) "No abstract in the index." else w$abstract)) })
  .decide <- function(dec) { i <- input$s_tbl_rows_selected; x <- sview(); if (!length(i)) return(showNotification("Select rows first."))
    sc <- .scr(); k <- x$item[i]; sc <- rbind(sc[!item %in% k], data.table(item = k, decision = dec, date = format(Sys.Date())))
    fwrite(sc, .scr_file, sep = ";"); stick(stick() + 1) }
  observeEvent(input$s_inc, .decide("include")); observeEvent(input$s_exc, .decide("exclude"))
  observeEvent(input$s_add, { i <- input$s_tbl_rows_selected; x <- sview(); if (!length(i)) return(showNotification("Select rows first."))
    w <- x[i]; okn <- 0; msg <- character(0)
    withProgress(message = "Downloading open-access PDFs", value = 0, for (k in seq_len(nrow(w))) {
      incProgress(1 / nrow(w)); r <- w[k]
      if (is.na(r$pdf_url)) { msg <- c(msg, paste0(substr(r$title, 1, 50), ": no open-access PDF - open the link, download it and add it in 3 Documents")); next }
      ref <- trimws(sprintf("%s (%s) %s. %s.%s", if (is.na(r$authors)) "" else r$authors, r$year, r$title, if (is.na(r$journal)) "" else r$journal,
                               if (!is.na(r$doi)) paste0(" https://doi.org/", r$doi) else ""))
      res <- tryCatch(dm_download_pdf(r$pdf_url, LIB_DIR, list(file = paste0(substr(gsub("[^A-Za-z0-9]+", "_", r$title), 1, 40), ".pdf"), title = r$title,
                                     reference = ref, year = r$year, url = if (!is.na(r$doi)) paste0("https://doi.org/", r$doi) else r$landing_url, doi = r$doi, person = input$person)),
                      error = function(e) { msg <<- c(msg, paste0(substr(r$title, 1, 50), ": ", conditionMessage(e))); NULL })
      if (!is.null(res)) okn <- okn + 1 })
    sc <- .scr(); sc <- rbind(sc[!item %in% w$item], data.table(item = w$item, decision = "include", date = format(Sys.Date()))); fwrite(sc, .scr_file, sep = ";")
    rv$tick <- rv$tick + 1; stick(stick() + 1)
    showModal(modalDialog(title = sprintf("%d PDF(s) added to the library", okn), if (length(msg)) tags$ul(lapply(msg, tags$li)), easyClose = TRUE)) })
  output$s_dl <- downloadHandler(function() paste0("DietMiner_search_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    function(file) { x <- copy(sview()); fwrite(x, file, sep = ";", dec = ",") })
  togets <- reactive({ stick(); rv$tick; x <- copy(sres()); if (!nrow(x)) return(x)
    sc <- .scr(); x <- x[item %in% sc[decision == "include"]$item & is.na(pdf_url)]
    if (!nrow(x)) return(x)
    m <- lapply(list.dirs(LIB_DIR, recursive = FALSE), function(d) dm_load(d)$meta)
    ld <- .dm_doi(unlist(lapply(m, function(z) z$doi %||% NA))); lt <- .dm_ntitle(unlist(lapply(m, function(z) z$title %||% z$reference %||% NA)))
    a <- .acc(); x[, access := a$access[match(item, a$item)]]
    x[(!is.na(doi) & .dm_doi(doi) %in% ld) | .dm_ntitle(title) %in% lt, access := "got it"]
    x[is.na(access), access := "to get"]; x })
  gview <- reactive({ x <- togets(); if (!nrow(x) || input$g_show == "all") x else x[access == input$g_show] })
  output$g_info <- renderUI({ x <- togets(); if (!nrow(x)) return(.help("Nothing to get: include works in Results first (the ones without an open-access PDF come here)."))
    .help(sprintf("%d works: %d to get, %d requested, %d not available, %d got.", nrow(x), sum(x$access == "to get"), sum(x$access == "requested"),
                  sum(x$access == "not available"), sum(x$access == "got it"))) })
  output$g_tbl <- DT::renderDT({ x <- gview(); if (!nrow(x)) return(NULL)
    lnk <- ifelse(!is.na(x$doi), paste0("https://doi.org/", x$doi), x$landing_url)
    v <- x[, .(access, year, title = htmltools::htmlEscape(title), authors, journal,
               open = ifelse(is.na(lnk), "", sprintf('<a class="btn btn-sm btn-outline-primary" href="%s" target="_blank">Open with CSIC access</a>', lnk)))]
    DT::datatable(v, escape = setdiff(seq_along(v), c(3, 6)), rownames = FALSE, selection = "multiple", options = list(pageLength = 10, scrollX = TRUE, dom = "ftip")) })
  .g_sel <- function() { i <- input$g_tbl_rows_selected; x <- gview(); if (!length(i)) { showNotification("Select rows first."); return(NULL) }; x[i] }
  observeEvent(input$g_got, { w <- .g_sel(); if (!is.null(w)) .set_acc(w$item, "got it") })
  observeEvent(input$g_req, { w <- .g_sel(); if (!is.null(w)) .set_acc(w$item, "requested") })
  observeEvent(input$g_na, { w <- .g_sel(); if (!is.null(w)) .set_acc(w$item, "not available") })
  observeEvent(input$g_reset, { w <- .g_sel(); if (!is.null(w)) .set_acc(w$item, "to get") })
  output$g_surad <- downloadHandler(function() paste0("DietMiner_papers_to_request_", format(Sys.Date(), "%Y%m%d"), ".csv"), function(file) {
    x <- gview(); i <- input$g_tbl_rows_selected; if (length(i)) x <- x[i] else x <- x[access %in% c("to get", "requested")]
    fwrite(x[, .(Authors = authors, Year = year, Title = title, `Journal / publisher` = journal, DOI = doi, Link = ifelse(!is.na(doi), paste0("https://doi.org/", doi), landing_url),
                 Status = access, Requested_by = input$person)], file, sep = ";") })
  observeEvent(input$g_mail, { w <- .g_sel(); if (is.null(w)) return(); w <- w[1]
    first <- trimws(strsplit(w$authors %||% "", "[;,]")[[1]][1]); if (is.na(first) || !nzchar(first)) first <- "author"
    subj <- paste0("Request for a copy of your paper: ", substr(w$title, 1, 90))
    body <- paste0("Dear Dr ", first, ",\n\n",
      "I am compiling diet data of Mediterranean marine species for the trophic database of the iMARES group (ICM-CSIC, Barcelona), used in our Ecopath with Ecosim models. ",
      "Your work would be very valuable for it, but we cannot access it through our library:\n\n",
      w$authors, " (", w$year, "). ", w$title, ". ", w$journal %||% "", if (!is.na(w$doi)) paste0(". https://doi.org/", w$doi) else "", "\n\n",
      "Would you be able to send me a PDF copy for research use? The data would be cited to your paper.\n\nThank you very much in advance.\n\nBest regards,\n",
      input$person, "\niMARES, Institut de Ciencies del Mar (ICM-CSIC), Barcelona")
    showModal(modalDialog(title = "E-mail to the author", size = "l", easyClose = TRUE,
      .help("Find the corresponding author's e-mail on the paper's page (Open with CSIC access), then copy the text or open it in your mail program."),
      textInput("g_mail_subj", "Subject", subj, width = "100%"), textAreaInput("g_mail_body", "Message", body, rows = 14, width = "100%"),
      footer = tagList(tags$a(class = "btn btn-primary", href = paste0("mailto:?subject=", utils::URLencode(subj, reserved = TRUE), "&body=", utils::URLencode(body, reserved = TRUE)),
                              "Open in my mail program"), actionButton("g_mail_req", "Mark as requested", class = "ms-1"), modalButton("Close"))))
    session$userData$g_mail_item <- w$item })
  observeEvent(input$g_mail_req, { it <- session$userData$g_mail_item; if (!is.null(it)) .set_acc(it, "requested"); removeModal() })
  ## --- template ---
  observe({
    p <- path.expand(input$tpl_path); if (!nzchar(p) || !file.exists(p)) return()
    r <- tryCatch(dm_read_template(p), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(r)) return(); rv$ref <- r; .save_settings(template = p)
    rg <- r$regions
    if (identical(r$format, "database")) {
      if (nrow(rg) && all(c("Code_region", "Region") %in% names(rg)))
        updateSelectInput(session, "m_r0", "Region (database code)", choices = c("", stats::setNames(rg$Code_region, paste0(rg$Region, " (", rg$Code_region, ")"))),
                          selected = rv$state$meta$region_0 %||% "")
      for (k in c("m_r1", "m_r2")) updateSelectInput(session, k, "Not used by the database", choices = c("-" = ""))
    } else if (nrow(rg)) { updateSelectInput(session, "m_r0", "Region_0", choices = c("", unique(na.omit(rg$Region_0))))
      updateSelectInput(session, "m_r1", "Region_1 (Notarbartolo)", choices = c("", unique(na.omit(rg$Region_1))))
      updateSelectInput(session, "m_r2", "Region_2 (MSFD)", choices = c("", unique(na.omit(rg$Region_2)))) }
  })
  observeEvent(input$tpl_up, { f <- file.path(LIB_DIR, paste0("template.", tolower(tools::file_ext(input$tpl_up$name)))); file.copy(input$tpl_up$datapath, f, overwrite = TRUE); updateTextInput(session, "tpl_path", value = f) })
  observeEvent(input$person, .save_settings(person = input$person), ignoreInit = TRUE)
  output$tpl_info <- renderUI({ r <- rv$ref; if (is.null(r)) return(.help("No template yet: records can be extracted, but codes and regions need it."))
    if (identical(r$format, "database"))
      .help(sprintf("Diet database: %d Diets_data columns, %s species codes (%s with a common name), %s non-taxonomic groups, %s regions, %d methods, %d life stages, %s references already in it.",
                    length(r$columns), format(nrow(r$taxa), big.mark = ","), format(sum(!is.na(r$taxa$n_common)), big.mark = ","), nrow(r$groups), nrow(r$regions),
                    NROW(r$methods), NROW(r$stages), format(length(r$references), big.mark = ",")))
    else .help(sprintf("Metaweb template: %d DATA_ENTRY columns, %s taxonomic codes, %s non-taxonomic groups, %s regions.", length(r$columns),
                  format(nrow(r$taxa), big.mark = ","), nrow(r$groups), nrow(r$regions))) })
  ## --- library ---
  lib <- reactive({ rv$tick; dm_library(LIB_DIR) })
  libv <- reactive({ L <- lib(); f <- input$lib_show %||% "all"; if (!nrow(L) || f == "all") return(L)
    if (f == "in_db") L[in_database == "yes"] else L[status == f] })
  output$lib_tbl <- DT::renderDT(DT::datatable(libv()[, !"id"], selection = "multiple", rownames = FALSE, options = list(pageLength = 10, dom = "ftp", scrollX = TRUE)))
  observeEvent(input$pdf_up, {
    for (i in seq_len(nrow(input$pdf_up))) {
      id <- dm_source_id(input$pdf_up$name[i]); last_id <- id; d <- file.path(LIB_DIR, id); dir.create(d, showWarnings = FALSE)
      file.copy(input$pdf_up$datapath[i], file.path(d, "source.pdf"))
      dm_save(d, list(meta = list(file = input$pdf_up$name[i], person = input$person), study = list(), records = data.table(), log = data.table()))
    }
    rv$tick <- rv$tick + 1
    if (nrow(input$pdf_up) == 1) { .open(last_id); showNotification("PDF added and opened: go to 4 Extract.") }
    else showNotification(sprintf("%d PDFs added - click one in the Library to open it.", nrow(input$pdf_up)))
  })
  observeEvent(input$pdf_dir_go, {
    d0 <- path.expand(trimws(input$pdf_dir)); if (!nzchar(d0) || !dir.exists(d0)) return(showNotification("That folder does not exist.", type = "warning"))
    .save_settings(pdf_dir = input$pdf_dir)
    f <- list.files(d0, "\\.pdf$", full.names = TRUE, ignore.case = TRUE, recursive = TRUE); if (!length(f)) return(showNotification("No PDFs in that folder.", type = "warning"))
    have <- unname(tools::md5sum(file.path(list.dirs(LIB_DIR, recursive = FALSE), "source.pdf"))); have <- have[!is.na(have)]
    new <- f[!unname(tools::md5sum(f)) %in% have]; if (!length(new)) return(showNotification("All the PDFs of that folder are already in the library."))
    tg <- isolate(togets()); matched <- 0L
    withProgress(message = "Adding PDFs", value = 0, for (k in seq_along(new)) { incProgress(1 / length(new), detail = basename(new[k]))
      id <- dm_source_id(basename(new[k])); d <- file.path(LIB_DIR, id); dir.create(d, showWarnings = FALSE); file.copy(new[k], file.path(d, "source.pdf"))
      meta <- list(file = basename(new[k]), person = input$person)
      tx <- paste(head(dm_page_text(new[k]), 2), collapse = " "); dd <- .dm_doi(regmatches(tx, regexpr("10\\.[0-9]{4,9}/[^[:space:]\"<>]+", tx)))
      dd <- sub("[.,;)]+$", "", dd)
      if (length(dd) && nrow(tg)) { w <- tg[!is.na(doi) & .dm_doi(doi) == dd][1]
        if (nrow(w) && !is.na(w$item)) { matched <- matched + 1L
          meta <- c(meta, list(doi = w$doi, title = w$title, year = w$year, url = paste0("https://doi.org/", w$doi),
                               reference = trimws(sprintf("%s (%s) %s. %s. https://doi.org/%s", w$authors %||% "", w$year, w$title, w$journal %||% "", w$doi))))
          .set_acc(w$item, "got it") } }
      dm_save(d, list(meta = meta, study = list(), records = data.table(), log = data.table())) })
    rv$tick <- rv$tick + 1
    showNotification(sprintf("%d new PDF(s) added to the library%s.", length(new), if (matched) sprintf(" (%d matched to 'Papers to get')", matched) else ""), duration = 10)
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
  observeEvent(input$lib_tbl_rows_selected, { i <- input$lib_tbl_rows_selected; L <- libv()
    if (length(i) == 1 && nrow(L) >= i && !identical(rv$src, L$id[i])) { .open(L$id[i]); showNotification(paste("Opened:", L$file[i])) } })
  observeEvent(input$open_src, { i <- input$lib_tbl_rows_selected; if (!length(i)) return(showNotification("Select a document first.")); .open(libv()$id[i[1]]) })
  .sel_docs <- function() { i <- input$lib_tbl_rows_selected; L <- libv(); if (!length(i)) { showNotification("Select documents in the table first.", type = "warning"); return(character(0)) }; L$id[i] }
  ## check documents against the diet database (DOI or a citation's title on the first pages)
  observeEvent(input$lib_check, { ids <- .sel_docs(); if (!length(ids)) return()
    refs <- .db_refs(); if (!length(refs)) return(showNotification("Give the diet database in 1 Database first.", type = "warning"))
    n_in <- 0L
    withProgress(message = "Checking against the database", value = 0, for (id in ids) { incProgress(1 / length(ids), detail = id)
      d <- file.path(LIB_DIR, id); st <- dm_load(d); if (is.null(st)) next
      h <- tryCatch(dm_in_database(st$meta$title %||% st$meta$reference %||% st$study$reference %||% NA, st$meta$doi %||% st$study$doi_url %||% NA, refs), error = function(e) NULL)
      if (is.null(h) || !h$in_database) h <- tryCatch(dm_pdf_in_database(file.path(d, "source.pdf"), refs), error = function(e) h)
      st$meta$in_db <- isTRUE(h$in_database); st$meta$db_reference <- if (isTRUE(h$in_database)) h$db_reference else NULL
      if (is.null(st$meta$doi) && !is.null(h$doi) && !is.na(h$doi)) st$meta$doi <- h$doi
      n_in <- n_in + isTRUE(h$in_database); dm_save(d, st) })
    rv$tick <- rv$tick + 1
    showNotification(sprintf("%d of %d document(s) already in the diet database (column in_database).", n_in, length(ids)), duration = 10) })
  output$cur_src <- renderText(if (is.null(rv$src)) "No source open." else paste("Open:", rv$state$meta$file))
  .meta <- function() list(file = rv$state$meta$file, doi = rv$state$meta$doi, title = rv$state$meta$title, person = input$person, reference = input$m_reference, year = input$m_year, url = input$m_url,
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
  ## the user's own key, in ~/.Renviron (their home folder only)
  key_tick <- reactiveVal(0)
  output$key_status <- renderUI({ key_tick()
    if (nzchar(Sys.getenv("ANTHROPIC_API_KEY"))) .help(tags$span(style = "color:#2e7d32", "\u2714 A key is saved on this computer: leave the box empty."))
    else .help(tags$span(style = "color:#b26a00", "No key on this computer yet: paste your own key below and click 'Save my key on this computer', or use the local model (Ollama), which needs none.")) })
  observeEvent(input$key_save, {
    k <- trimws(input$cl_key); if (!nzchar(k)) return(showNotification("Paste your key in the box first.", type = "warning"))
    if (!grepl("^sk-ant-", k)) return(showNotification("That does not look like an Anthropic key (it starts with sk-ant-).", type = "warning"))
    dm_save_key(k); Sys.setenv(ANTHROPIC_API_KEY = k); updateTextInput(session, "cl_key", value = ""); key_tick(key_tick() + 1)
    showNotification("Key saved on this computer (~/.Renviron). DietMiner will use it from now on.", type = "message") })
  observeEvent(input$key_forget, { dm_save_key(NULL); Sys.unsetenv("ANTHROPIC_API_KEY"); key_tick(key_tick() + 1)
    showNotification("Key removed from this computer.", type = "message") })
  observeEvent(input$go, {
    if (is.null(rv$state)) { i <- input$lib_tbl_rows_selected; L <- lib()            # open the selected source, or the only one
      if (length(i)) .open(L$id[i]) else if (nrow(L) == 1) .open(L$id[1]) }
    if (is.null(rv$state)) return(showNotification("Open a source first: in 3 Documents select a PDF in the Library and click 'Open the selected source'.", type = "warning", duration = 10))
    if (input$engine == "ollama" && !nzchar(input$ol_model %||% "")) return(showNotification("Choose an Ollama model (List models).", type = "warning"))
    n <- .extract_open(input$pages, "Reading the source")
    if (n) .go_tab("5 Validate")
  })
  ## read the open document (all pages, or those given) and store its records; returns the number read
  .extract_open <- function(pages = "", msg = "Reading the source") {
    pdf <- .pdf(); pg <- dm_parse_pages(pages, dm_pages(pdf))
    withProgress(message = msg, value = 0, {
      res <- dm_extract(pdf, input$engine, pg, input$chunk, model = if (input$engine == "claude") input$cl_model else input$ol_model,
                        key = .key(), url = input$ol_url, images = switch(input$ol_img, always = TRUE, never = FALSE, "auto"),
                        save_dir = rv$dir, progress = function(v, d) setProgress(v, detail = d), extra = input$extra, context = input$ctx)
    })
    s <- rv$state; s$log <- rbind(s$log %||% data.table(), res$log, fill = TRUE)
    if (nrow(res$records)) {
      old <- s$records %||% data.table()
      ## records of pages read again replace the old ones of those pages
      if (nrow(old)) old <- old[!as.integer(page) %in% pg]
      ## new ids after the highest id left (ids of records kept never repeat)
      r <- res$records; if (nrow(old)) r[, rec_id := sprintf("r%04d", max(as.integer(sub("^r", "", old$rec_id)), 0L, na.rm = TRUE) + seq_len(.N))]
      r <- if (!is.null(rv$ref)) dm_codes(r, rv$ref) else r[, `:=`(prey_code = NA_character_, prey_match = "none", predator_code = NA_character_, predator_match = "none")]
      s$records <- rbind(old, r, fill = TRUE)
    }
    s$study <- modifyList(res$study, s$study %||% list())
    s$records <- dm_validate(s$records, s$study, .text(), ref = rv$ref)
    rv$state <- s
    if (!nzchar(input$m_reference) && !is.null(s$study$reference)) updateTextAreaInput(session, "m_reference", value = s$study$reference)
    if (is.na(input$m_year) && !is.null(s$study$year_publication)) updateNumericInput(session, "m_year", value = s$study$year_publication)
    if (!nzchar(input$m_url) && !is.null(s$study$doi_url)) updateTextInput(session, "m_url", value = s$study$doi_url)
    .store()
    e <- res$log[ok == FALSE]
    showNotification(sprintf("%d record(s) read%s.", nrow(res$records), if (nrow(e)) paste0("; ", nrow(e), " request(s) failed: ", sub("[.]+$", "", e$error[1])) else ""),
                     type = if (nrow(e)) "warning" else "message", duration = 10)
    nrow(res$records)
  }
  observeEvent(input$lib_batch, { ids <- .sel_docs(); if (!length(ids)) return()
    if (input$engine == "claude" && !nzchar(.key())) return(showNotification("No API key: save your key in 4 Extract, or choose the local model (Ollama) there.", type = "warning", duration = 10))
    if (input$engine == "ollama" && !nzchar(input$ol_model %||% "")) return(showNotification("Choose an Ollama model in 4 Extract first.", type = "warning"))
    L <- lib(); L <- L[id %in% ids]
    skip <- if (isTRUE(input$lib_batch_all)) character(0) else L[in_database == "yes", id]
    todo <- setdiff(ids, skip); if (!length(todo)) return(showNotification("All the selected documents are already in the diet database (tick 'also those already in the database' to extract them anyway).", duration = 10))
    tot <- 0L
    for (k in seq_along(todo)) { .open(todo[k])
      tot <- tot + tryCatch(.extract_open("", sprintf("Document %d of %d: %s", k, length(todo), rv$state$meta$file %||% todo[k])),
                            error = function(e) { showNotification(paste(todo[k], conditionMessage(e)), type = "error"); 0L }) }
    rv$tick <- rv$tick + 1
    showModal(modalDialog(title = "Batch extraction done", sprintf("%d document(s) read, %d records%s. Check them one by one in 5 Validate (Document menu, or 'Next document to validate').",
                                                                    length(todo), tot, if (length(skip)) sprintf("; %d left out because they are already in the database", length(skip)) else ""),
                          footer = tagList(modalButton("Close"), actionButton("batch_to_val", "Go to 5 Validate", class = "btn-primary")), easyClose = TRUE)) })
  observeEvent(input$batch_to_val, { removeModal(); L <- lib(); w <- L[status == "to validate"]; if (nrow(w)) .open(w$id[1]); .go_tab("5 Validate") })
  ## 5 Validate: move between the documents
  observe({ L <- lib(); w <- if (nrow(L)) L[records > 0] else L
    ch <- if (nrow(w)) stats::setNames(w$id, sprintf("%s  [%s: %d pending, %d accepted]", substr(w$file, 1, 60), w$status, w$pending, w$accepted)) else character(0)
    updateSelectInput(session, "v_doc", choices = ch, selected = if (!is.null(rv$src) && rv$src %in% w$id) rv$src else character(0)) })
  observeEvent(input$v_doc, { if (nzchar(input$v_doc %||% "") && !identical(input$v_doc, rv$src)) .open(input$v_doc) }, ignoreInit = TRUE)
  observeEvent(input$v_next, { L <- lib(); w <- L[status == "to validate" & id != (rv$src %||% "")]
    if (!nrow(w)) return(showNotification("No other document waiting for validation.")); .open(w$id[1]) })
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
  ## --- guide: where the user is and what to do next (shown on every tab) ---
  .go_tab <- function(tab) bslib::nav_select("nav", tab, session = session)
  guide <- reactive({
    r <- recs(); L <- lib(); pend <- if (nrow(r)) sum(r$status == "pending") else 0L; acc <- if (nrow(r)) sum(r$status == "accepted") else 0L
    keyless <- identical(input$engine, "claude") && !nzchar(Sys.getenv("ANTHROPIC_API_KEY")) && !nzchar(input$cl_key %||% "")
    done <- c(db = !is.null(rv$ref), pdf = nrow(L) > 0, open = !is.null(rv$state), read = nrow(r) > 0, checked = nrow(r) > 0 && pend == 0, saved = acc > 0 && pend == 0)
    n <- if (!done[["db"]]) list(i = 1, tab = "1 Database", txt = "Give the diet database: paste its path (or click 'or upload it'). DietMiner shows what it holds and uses it to skip papers already in it.")
      else if (!done[["pdf"]]) list(i = 2, tab = "2 Find", txt = "Find new papers (searches flag the ones already in the database), or add PDFs you have in 3 Documents.")
      else if (!done[["open"]]) list(i = 3, tab = "3 Documents", txt = "Select documents: 'Check selected against the database', then open one, or 'Extract selected (batch)'.")
      else if (!done[["read"]] && keyless) list(i = 4, tab = "4 Extract", txt = "Paste your own API key and click 'Save my key on this computer' (once), or choose 'Local model (Ollama)'. Then click Extract.")
      else if (!done[["read"]]) list(i = 4, tab = "4 Extract", txt = paste0("Click the green Extract button to read '", rv$state$meta$file %||% "the document", "' with AI. It takes a minute or two."))
      else if (!done[["checked"]]) list(i = 5, tab = "5 Validate", txt = sprintf("Check the %d records waiting: click a row to see its page, correct what is wrong, then accept or reject. 'Next document to validate' moves through a batch.", pend))
      else list(i = 6, tab = "6 Add to database", txt = "Done with this document: add the accepted records to the diet database, or go on with the next document.")
    list(done = done, next_step = n) })
  output$guide <- renderUI({ g <- guide(); d <- g$done; n <- g$next_step
    lab <- c("1 Database", "2 Find or add", "3 Documents", "4 Extract", "5 Validate", "6 Add to database")
    st <- vapply(seq_along(lab), function(k) if (k == n$i) "now" else if (k < n$i || d[[k]]) "done" else "", "")
    tags$div(class = "dm-guide",
      tags$div(class = "dm-steps", lapply(seq_along(lab), function(k) tags$span(class = paste("dm-step", st[k]), paste0(if (st[k] == "done") "\u2714 " else "", lab[k])))),
      tags$div(class = "dm-next", tags$b("Next: "), n$txt, " ",
        if (!identical(input$nav, n$tab)) actionButton("guide_go", paste0("Go to ", sub("^[0-9] ", "", n$tab), " \u2192"), class = "btn-sm btn-primary ms-2"))) })
  observeEvent(input$guide_go, .go_tab(guide()$next_step$tab))
  view <- reactive({ r <- copy(recs()); if (!nrow(r)) return(r)
    f <- input$f_sev; if (f %in% c("error", "warn", "ok")) r <- r[severity == f] else if (f == "pending") r <- r[status == "pending"]
    for (k in setdiff(SHOW_COLS, names(r))) set(r, j = k, value = NA); r[, SHOW_COLS, with = FALSE] })
  output$val_summary <- renderUI({ r <- recs(); if (!nrow(r)) return(.help("No records: open a source and extract it."))
    tags$p(sprintf("%d records: %d errors, %d warnings, %d ok | %d accepted, %d rejected, %d pending | prey codes: %d from the template, %d groups, %d new, %d missing",
                   nrow(r), sum(r$severity == "error"), sum(r$severity == "warn"), sum(r$severity == "ok"), sum(r$status == "accepted"), sum(r$status == "rejected"),
                   sum(r$status == "pending"), sum(r$prey_match %in% c("name", "old name", "genus", "common name", "name as written", "English name", "curator")), sum(r$prey_match %in% "group"),
                   sum(r$prey_match %in% "new"), sum(is.na(r$prey_code)))) })
  output$rec_tbl <- DT::renderDT({
    v <- view(); if (!nrow(v)) return(NULL); ed <- which(names(v) %in% EDITABLE) - 1
    DT::datatable(v, rownames = FALSE, selection = "multiple", editable = list(target = "cell", disable = list(columns = setdiff(seq_along(v) - 1, ed))),
                  options = list(pageLength = 25, scrollX = TRUE, dom = "ftip", columnDefs = list(list(width = "260px", targets = which(names(v) == "flags") - 1)))) |>
      DT::formatStyle("severity", target = "row", backgroundColor = DT::styleEqual(c("error", "warn"), c("#f8d7da", "#fff3cd")))
  })
  .set <- function(ids, col, val) { s <- rv$state; s$records[rec_id %in% ids, (col) := val]; rv$state <- s; .store() }
  .sel_ids <- function() { i <- input$rec_tbl_rows_selected; if (!length(i)) { showNotification("Select rows first."); return(character(0)) }; view()$rec_id[i] }
  observeEvent(input$acc, { ids <- .sel_ids(); if (length(ids)) .set(ids, "status", "accepted") })
  observeEvent(input$rej, { ids <- .sel_ids(); if (length(ids)) .set(ids, "status", "rejected") })
  observeEvent(input$undo, { ids <- .sel_ids(); if (length(ids)) .set(ids, "status", "pending") })
  observeEvent(input$acc_ok, { r <- recs(); ids <- r[severity != "error" & status == "pending" & !is_subtotal %in% TRUE, rec_id]; if (length(ids)) .set(ids, "status", "accepted")
    showNotification(sprintf("%d record(s) accepted.", length(ids))) })
  observeEvent(input$reval, { req(rv$state); s <- rv$state; r <- s$records
    if (!is.null(rv$ref)) r <- dm_codes(r, rv$ref); s$records <- dm_validate(r, s$study, .text(), ref = rv$ref); rv$state <- s; .store() })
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
    s$records <- dm_validate(r, s$study, .text(), ref = rv$ref); rv$state <- s; .store()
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
  output$sum_plot_ui <- renderUI(if (!NROW(tryCatch(recs(), error = function(e) NULL))) .help("Open a document with records to see the sum of each diet table.") else plotOutput("sum_plot", height = "420px"))
  output$sum_plot <- renderPlot({ r <- recs(); if (!nrow(r)) return(NULL)
    r <- copy(r)[!is_subtotal %in% TRUE]
    for (v in c("weight", "number", "iri")) if (!v %in% names(r)) set(r, j = v, value = NA_real_)
    for (v in c("weight", "number", "iri")) set(r, i = which(r[[v]] < 0 | r[[v]] > 100), j = v, value = NA_real_)   # misread values left out, as in the checks
    r[, diet := substr(gsub("\\|(NA\\|)+", "|", gsub("\\|NA$", "", diet_key)), 1, 70)]
    s <- melt(r[, .(weight = sum(weight, na.rm = TRUE) * NA^all(is.na(weight)), number = sum(number, na.rm = TRUE) * NA^all(is.na(number)),
                    iri = sum(iri, na.rm = TRUE) * NA^all(is.na(iri))), by = diet], id.vars = "diet", na.rm = TRUE)
    if (!nrow(s)) return(NULL)
    ggplot(s, aes(value, diet, fill = variable)) + geom_col(position = "dodge") + geom_vline(xintercept = c(90, 110), linetype = "dashed", colour = "grey40") +
      scale_fill_manual(values = c(weight = "#3d5a40", number = "#c58b3c", iri = "#5b7fa6"), name = NULL) + labs(x = "Sum of the diet (%)", y = NULL) +
      wm_theme(base_size = 13) + theme(plot.background = element_rect(fill = "white", colour = NA), legend.position = "bottom") })
  output$code_hits <- renderTable({ q <- .dm_norm(input$code_q); r <- rv$ref; if (!nzchar(q) || is.null(r)) return(NULL)
    a <- r$taxa[grepl(q, n_valid, fixed = TRUE) | grepl(q, n_old, fixed = TRUE), .(code = Valid_code, name = valid_name, family = Family)][1:min(.N, 12)]
    g <- if (nrow(r$groups)) r$groups[grepl(q, tolower(paste(Group_name, Description.and.examples)), fixed = FALSE), .(code = Group_code, name = Group_name, family = "group")] else NULL
    rbind(a, g, fill = TRUE) })
  ## --- answer key comparison ---
  bm_key <- reactive({ req(input$bm_file); f <- input$bm_file$datapath
    k <- if (grepl("\\.xlsx$", input$bm_file$name, ignore.case = TRUE)) { sh <- readxl::excel_sheets(f); readxl::read_excel(f, if ("answer_key" %in% sh) "answer_key" else sh[1]) }
         else fread(f, sep = "auto", dec = "auto")
    as.data.table(k) })
  observe({ k <- bm_key(); lab <- if ("test_id" %in% names(k)) paste(k$test_id, substr(k$Reference, 1, 90)) else substr(k$Reference, 1, 100)
    ch <- sort(unique(lab)); updateSelectInput(session, "bm_ref", choices = ch, selected = rv$state$meta$bm_ref %||% ch[1]) })
  bm_out <- reactiveVal(NULL)
  bm_res <- function() { x <- bm_out(); req(x); x }
  observeEvent(input$bm_go, { tryCatch(bm_out(.bm_run()), error = function(e) showNotification(conditionMessage(e), type = "warning", duration = 8)) })
  .bm_run <- function() {
    k <- bm_key(); lab <- if ("test_id" %in% names(k)) paste(k$test_id, substr(k$Reference, 1, 90)) else substr(k$Reference, 1, 100)
    k <- k[lab == input$bm_ref]; r <- recs()
    if (!nrow(r)) stop("No records in the open source: extract it first.")
    if (!nrow(k)) stop("No records of this reference in the answer key.")
    if (isTRUE(input$bm_acc)) r <- r[status == "accepted"]
    r <- r[!is_subtotal %in% TRUE]
    s <- rv$state; s$meta$bm_ref <- input$bm_ref; rv$state <- s; dm_save(rv$dir, s)
    dm_benchmark(dm_data_entry(r, rv$state$study, .meta(), DM_COLUMNS), k) }
  output$bm_sum <- renderUI({ x <- bm_res()$summary
    tags$table(class = "table table-sm table-striped", style = "font-size:.9rem",
      tags$tbody(lapply(seq_len(nrow(x)), function(i) tags$tr(
        tags$td(style = if (!startsWith(x$measure[i], " ")) "font-weight:600" else "padding-left:1.4rem", trimws(x$measure[i])),
        tags$td(style = "text-align:right;font-weight:600", x$value[i]))))) })
  output$bm_det <- DT::renderDT(DT::datatable(bm_res()$detail, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE, dom = "ftip")) |>
    DT::formatStyle("match", target = "row", backgroundColor = DT::styleEqual(c("missed", "extra (not in key)", "found (prey genus)"), c("#f8d7da", "#fff3cd", "#e8f1fb"))))
  output$bm_dl <- downloadHandler(function() paste0("DietMiner_vs_answer_key_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    function(file) fwrite(bm_res()$detail, file, sep = ";", dec = ","))
  ## --- extraction contexts: edit, save, compare ---
  observeEvent(input$ctx_edit_from, { f <- input$ctx_edit_from; req(f, file.exists(f))
    updateTextAreaInput(session, "ctx_text", value = paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")) })
  observeEvent(input$ctx_save, {
    nm <- gsub("[^A-Za-z0-9_.-]+", "_", trimws(input$ctx_new_name)); if (!nzchar(nm)) return(showNotification("Give the new version a name.", type = "warning"))
    d <- CTX_DIRS[2]; dir.create(d, recursive = TRUE, showWarnings = FALSE); f <- file.path(d, paste0(sub("\\.md$", "", nm), ".md"))
    if (file.exists(f)) return(showNotification("A version with this name exists: pick another name (versions are not overwritten).", type = "warning"))
    writeLines(enc2utf8(input$ctx_text), f, useBytes = TRUE)
    ch <- .ctx_choices(); for (id in c("ctx", "ctx_edit_from")) updateSelectInput(session, id, choices = ch, selected = if (id == "ctx") input$ctx else f)
    updateSelectizeInput(session, "ctx_cmp", choices = ch, selected = c(input$ctx_cmp, f))
    showNotification(paste("Saved:", basename(f)), type = "message") })
  ctx_res <- reactiveVal(NULL)
  observeEvent(input$ctx_go, {
    tryCatch({
      req(length(input$ctx_cmp) >= 1); k <- bm_key(); lab <- if ("test_id" %in% names(k)) paste(k$test_id, substr(k$Reference, 1, 90)) else substr(k$Reference, 1, 100)
      k <- k[lab == input$bm_ref]; if (!nrow(k)) stop("Load the answer key and pick the reference of the open source above.")
      pdf <- .pdf(); pg <- dm_parse_pages(input$pages, dm_pages(pdf))
      withProgress(message = "Reading the source with each version", value = 0, {
        ctx_res(dm_context_eval(pdf, k, input$ctx_cmp, rv$ref, input$engine, if (input$engine == "claude") input$cl_model else input$ol_model,
                                .key(), input$ol_url, pg, input$chunk, cache_dir = file.path(LIB_DIR, "context_cache"),
                                progress = function(v, d) setProgress(v, detail = d)))
      })
      fwrite(cbind(time = format(Sys.time(), "%Y-%m-%d %H:%M"), source = basename(pdf), ctx_res()), file.path(LIB_DIR, "context_comparisons.csv"), append = TRUE, sep = ";", dec = ",")
    }, error = function(e) showNotification(conditionMessage(e), type = "warning", duration = 10)) })
  output$ctx_tbl <- DT::renderDT({ x <- ctx_res(); req(x)
    DT::datatable(x, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) |> DT::formatPercentage(intersect(c("recall", "precision"), names(x)), 0) })
  output$ctx_plot <- renderPlot({ x <- ctx_res(); req(x, "recall" %in% names(x))
    d <- melt(x[, .(context, recall, precision)], id.vars = "context", variable.name = "score")
    ggplot(d, aes(value, context, fill = score)) + geom_col(position = position_dodge(width = 0.7), width = 0.65) +
      scale_x_continuous(limits = c(0, 1), labels = scales::percent) + scale_fill_manual(values = c(recall = "#0072B2", precision = "#E69F00"), name = NULL) +
      labs(x = NULL, y = NULL, title = "Records found (recall) and records read that are right (precision)") + wm_theme(base_size = 12, grid = "x") }, res = 110)
  ## --- export ---
  .x_rows <- function(r) { if (!nrow(r)) return(r)
    r <- r[status %in% input$x_status]; if (isTRUE(input$x_sub)) r <- r[!is_subtotal %in% TRUE]; if (isTRUE(input$x_err)) r <- r[severity != "error"]; r }
  xr <- reactive(.x_rows(recs()))
  .de <- function(r, st, meta) dm_data_entry(r, st, meta, if (is.null(rv$ref)) DM_COLUMNS else rv$ref$columns)
  .sheet <- function() if (identical(rv$ref$format, "database")) "Diets_data" else "DATA_ENTRY"
  output$x_info <- renderUI(.help(sprintf("%d of %d records will be exported.", nrow(xr()), nrow(recs()))))
  output$x_prev <- DT::renderDT({ r <- xr(); if (!nrow(r)) return(NULL)
    DT::datatable(.de(r, rv$state$study, .meta()), rownames = FALSE, options = list(scrollX = TRUE, pageLength = 10, dom = "tip")) })
  .ref_row <- function(m) data.table(`References inserted in the database` = m$reference, Publication_year = m$year, DOI_URL = m$url, Added_by = paste0(m$person, " (DietMiner)"))
  .file_base <- function() gsub("[^A-Za-z0-9]+", "_", sub("\\.pdf$", "", rv$state$meta$file %||% "source"))
  output$dl_xlsx <- downloadHandler(function() paste0("DATA_ENTRY_", .file_base(), ".xlsx"), function(file) {
    m <- .meta(); r <- xr(); dm_export_xlsx(file, .de(r, rv$state$study, m), dm_new_codes(r), .ref_row(m), rv$state$log %||% data.table(), dm_details(r), .sheet()) })
  output$dl_csv <- downloadHandler(function() paste0("DATA_ENTRY_", .file_base(), ".csv"), function(file)
    fwrite(.de(xr(), rv$state$study, .meta()), file, sep = ";", dec = ","))
  ## accepted records of every source in the library
  .all_parts <- function() {
    parts <- lapply(list.dirs(LIB_DIR, recursive = FALSE), function(d) { s <- dm_load(d); if (is.null(s) || !nrow(s$records %||% data.table())) return(NULL)
      r <- s$records[status == "accepted" & !is_subtotal %in% TRUE & severity != "error"]; if (!nrow(r)) return(NULL)
      m <- modifyList(s$meta %||% list(), list(curator = input$curator))
      list(de = .de(r, s$study, m), nc = dm_new_codes(r), ref = .ref_row(m), log = cbind(source = basename(d), s$log), det = cbind(source = basename(d), dm_details(r))) })
    Filter(Negate(is.null), parts)
  }
  .all_rows <- function() { p <- .all_parts(); if (!length(p)) data.table() else rbindlist(lapply(p, `[[`, "de"), fill = TRUE) }
  output$dl_all_csv <- downloadHandler(function() paste0(.sheet(), "_all_sources_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    function(file) fwrite(.all_rows(), file, sep = ";", dec = ","))
  .db_path <- function() path.expand(input$tpl_path %||% "")
  output$dl_db_rows <- downloadHandler(function() paste0("Diets_data_to_add_", format(Sys.Date(), "%Y%m%d"), ".csv"), function(file) {
    rows <- .all_rows(); p <- .db_path()
    if (nrow(rows) && file.exists(p) && !identical(tolower(tools::file_ext(p)), "xlsx")) {
      i <- tryCatch(dm_append_database(p, rows, write = FALSE), error = function(e) NULL)
      if (!is.null(i)) { rows <- rows[!.dm_ntitle(Reference) %in% .dm_ntitle(i$skipped_refs)]; if ("ID" %in% names(rows) && nrow(rows)) rows[, ID := i$first_id + seq_len(.N) - 1L] }
    }
    fwrite(rows, file, na = "") })
  observeEvent(input$db_add, {
    p <- .db_path(); if (!nzchar(p) || !file.exists(p)) return(showNotification("Give the diet database in 3 Documents first.", type = "warning"))
    i <- tryCatch(dm_append_database(p, .all_rows(), write = FALSE), error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 15); NULL })
    if (is.null(i)) return()
    if (!i$n_new) return(showModal(modalDialog(title = "Nothing new to add", sprintf("All %d accepted records are from references already in the database.", i$n_skipped), easyClose = TRUE)))
    if (!i$kind %in% c("csv", "sqlite")) return(showNotification("DietMiner cannot write into an Access file on this computer: click 'Rows to add to Diets_data (.csv)' and append them in Access, or give the CSV folder in 3 Documents.", type = "warning", duration = 15))
    showModal(modalDialog(title = "Add to the diet database?",
      tags$p(sprintf("%d records from %d reference(s) will be added to Diets_data (IDs from %d), in %s.", i$n_new, i$n_refs, i$first_id, p)),
      if (i$n_skipped) tags$p(sprintf("%d records left out: their reference is already in the database.", i$n_skipped)),
      tags$p("A copy of Diets_data as it is now goes to backups/ first."),
      footer = tagList(modalButton("Cancel"), actionButton("db_add_ok", "Add them", class = "btn-primary"))))
  })
  observeEvent(input$db_add_ok, { removeModal()
    i <- tryCatch(dm_append_database(.db_path(), .all_rows(), write = TRUE), error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 15); NULL })
    if (is.null(i)) return()
    r <- tryCatch(dm_read_database(.db_path()), error = function(e) NULL); if (!is.null(r)) rv$ref <- r
    showNotification(sprintf("%d records added to %s.", i$n_new, basename(i$file)), type = "message", duration = 10) })
  output$dl_all <- downloadHandler(function() paste0("DATA_ENTRY_all_sources_", format(Sys.Date(), "%Y%m%d"), ".xlsx"), function(file) {
    parts <- .all_parts()
    dm_export_xlsx(file, rbindlist(lapply(parts, `[[`, "de"), fill = TRUE), unique(rbindlist(lapply(parts, `[[`, "nc"), fill = TRUE), by = "Valid_code"),
                   rbindlist(lapply(parts, `[[`, "ref"), fill = TRUE), rbindlist(lapply(parts, `[[`, "log"), fill = TRUE),
                   rbindlist(lapply(parts, `[[`, "det"), fill = TRUE), .sheet()) })
}

shinyApp(ui, server)
