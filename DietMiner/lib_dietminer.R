## EwE tool suite - DietMiner. This file: DietMiner/lib_dietminer.R
## =================================================================
## lib_dietminer.R
## Created by: Daniel Vilas
##
## Functions of DietMiner: read diet data (stomach contents, stable
## isotopes, metabarcoding...) from papers, reports and grey literature in
## any language with an AI model, check them, and write them in the format
## of the group's trophic database (metaweb template, DATA_ENTRY tab).
##
##   dm_read_template()   columns, taxonomic codes, non-taxonomic groups and
##                        regions of the metaweb template (.xlsx)
##   dm_extract()         one source (PDF) -> study + records, page chunk by
##                        page chunk, with the Claude API or a local model
##                        (Ollama); every answer is kept as JSON
##   dm_codes()           names -> codes of the template (scientific name,
##                        old name, genus, non-taxonomic group), new codes
##                        proposed in the template's style
##   dm_validate()        checks per record and per diet (sums, ranges,
##                        years, places, values found on the page)
##   dm_verify()          second reading: the model checks each record
##                        against the pages (agree / wrong / unsure)
##   dm_data_entry()      records -> DATA_ENTRY rows (template columns)
##   dm_export_xlsx()     DATA_ENTRY + new codes + reference + log
##
## Keys are never written: the Claude key comes from the environment
## (ANTHROPIC_API_KEY) or is typed in the app and kept in memory only.
## =================================================================

suppressPackageStartupMessages({ library(data.table); library(jsonlite) })

DM_PROMPT_VERSION <- "dietminer-1"
DM_CLAUDE_MODELS <- c("claude-sonnet-5-5", "claude-opus-5-5", "claude-haiku-5-5")
## DATA_ENTRY columns of the template (read from the file when given)
DM_COLUMNS <- c("Code_predator", "Code_prey", "predator_number", "samples_number", "Sex", "WEIGHT", "NUMBER", "SD Number",
  "FREQUENCY", "IRI", "VOLUME", "Mean_SIA_MixedModels", "SD_SIA_MixedModels", "95%CI_Min_SIA_MixedModels",
  "95%CI_Max_SIA_MixedModels", "Presence_(no_number_data)", " both_prey", "quantitativeanalysis", "Data",
  "Measurement_subject", "Size_measure (cm)", "Min_Size (cm)", "Max_Size (cm)", "Mean_Size (cm)", "Method",
  "Beginning_year", "End_year", "Region_specific", "Latitude", "Longitude", "Mean Latitutde", "Mean Longitude",
  "Min_depth (m)", "Max_depth (m)", "Mean_depth (m)", "Region_0", "Region_1", "Region_2", "Season", "Month",
  "Comments", "Reference", "URL", "Person_adding_data", "Year of publication", "pdf (yes/no)",
  "Person_correcting_data", "Correction_comments")
## numeric fields of a record (percentages 0-100; SIA 0-1)
DM_PCT <- c("weight", "number", "frequency", "iri", "volume")
DM_SIA <- c("sia_mean", "sia_sd", "sia_ci_min", "sia_ci_max")

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
.dm_norm <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[[:space:]]+", " ", x)
  x <- gsub("\\b(sp|spp|ssp|indet|ind|n\\.? ?i|cf|aff)\\b\\.?", "", x)
  trimws(gsub("[^a-z ]", " ", x)) |> (\(s) gsub(" +", " ", s))() |> trimws()
}

## --- Template --------------------------------------------------------------
## The template is either the group's diet database (Access .accdb/.mdb, or
## a folder with its tables exported as CSV: Species_data, Region,
## Diet_method, Collecting_data_codes, Diets_data) or the metaweb Excel
## template (data_entry_metaweb.xlsx). Read on this computer only; nothing
## of it is written outside the DietMiner library.
dm_read_template <- function(path) {
  if (dir.exists(path) || grepl("\\.(accdb|mdb)$", path, ignore.case = TRUE)) return(dm_read_database(path))
  sh <- readxl::excel_sheets(path)
  cols <- if ("DATA_ENTRY" %in% sh) names(readxl::read_excel(path, "DATA_ENTRY", n_max = 0, .name_repair = "minimal")) else DM_COLUMNS
  taxa <- if ("Taxonomic_codes" %in% sh) as.data.table(readxl::read_excel(path, "Taxonomic_codes", col_types = "text")) else data.table()
  ng <- if ("Non_taxonomic_groups" %in% sh) {
    g <- as.data.table(readxl::read_excel(path, "Non_taxonomic_groups", col_names = FALSE, col_types = "text"))
    h <- which(apply(g, 1, function(r) any(grepl("^Group_name$", r))))[1]
    if (is.na(h)) data.table() else { setnames(g, make.names(unlist(g[h]), unique = TRUE)); g[(h + 1):.N][!is.na(Group_name)] }
  } else data.table()
  if (nrow(ng) && "Group.code" %in% names(ng)) setnames(ng, "Group.code", "Group_code")
  ## a few group rows have the code in the name column's neighbour only
  if (nrow(ng) && "Group_code" %in% names(ng)) ng[is.na(Group_code) & grepl("_grp$", Group_name), `:=`(Group_code = Group_name)]
  reg <- if ("Region" %in% sh) as.data.table(readxl::read_excel(path, "Region", col_types = "text")) else data.table()
  if (nrow(taxa)) taxa[, `:=`(n_valid = .dm_norm(valid_name), n_old = .dm_norm(Old_name))]
  list(path = path, format = "metaweb", columns = cols, taxa = taxa, groups = ng, regions = reg)
}
## mdb-export of the mdbtools (macOS: brew install mdbtools; Linux: apt
## install mdbtools); on Windows the Access ODBC driver
.dm_mdb <- function(prog) {
  p <- Sys.which(prog); if (nzchar(p)) return(unname(p))
  for (d in c("/opt/homebrew/bin", "/usr/local/bin", "/usr/bin")) if (file.exists(file.path(d, prog))) return(file.path(d, prog))
  ""
}
dm_db_table <- function(path, table) {
  if (dir.exists(path)) {
    f <- list.files(path, paste0("^", table, "(_[A-Za-z]+)?\\.csv$"), full.names = TRUE, ignore.case = TRUE)
    if (!length(f)) return(NULL)
    return(fread(f[1], colClasses = "character", encoding = "UTF-8"))
  }
  ex <- .dm_mdb("mdb-export")
  if (nzchar(ex)) {
    out <- suppressWarnings(system2(ex, shQuote(c(path, table), type = if (.Platform$OS.type == "windows") "cmd" else "sh"), stdout = TRUE, stderr = FALSE))
    if (!length(out) || !is.null(attr(out, "status"))) return(NULL)
    return(fread(text = paste0(paste(out, collapse = "\n"), "\n"), colClasses = "character", encoding = "UTF-8"))
  }
  if (.Platform$OS.type == "windows" && requireNamespace("odbc", quietly = TRUE) && requireNamespace("DBI", quietly = TRUE)) {
    con <- DBI::dbConnect(odbc::odbc(), .connection_string = paste0("Driver={Microsoft Access Driver (*.mdb, *.accdb)};Dbq=", normalizePath(path), ";"))
    on.exit(DBI::dbDisconnect(con))
    if (!table %in% DBI::dbListTables(con)) return(NULL)
    d <- as.data.table(DBI::dbReadTable(con, table)); for (v in names(d)) set(d, j = v, value = as.character(d[[v]])); return(d)
  }
  stop("To read the Access database install mdbtools (macOS: brew install mdbtools; Linux: apt install mdbtools), ",
       "or on Windows the odbc package and the Microsoft Access driver; or export its tables as CSV to a folder and give the folder.")
}
dm_read_database <- function(path) {
  sp <- dm_db_table(path, "Species_data")
  if (is.null(sp) || !all(c("Code_species", "Scientific_name") %in% names(sp))) stop("No Species_data table (Code_species, Scientific_name) in ", path)
  dd <- dm_db_table(path, "Diets_data")
  cols <- if (!is.null(dd)) names(dd) else c("ID", "Code_predator", "Code_prey", "%_weight_prey", "%_volume_prey", "%_both_prey", "Ocurrence",
                                               "Data", "Method", "Beginning_year", "End_year", "Region", "Reference")
  for (v in c("Family", "Common_name")) if (!v %in% names(sp)) set(sp, j = v, value = NA_character_)
  taxa <- sp[!is.na(Code_species) & nzchar(Code_species), .(Valid_code = Code_species, valid_name = Scientific_name, Old_name = NA_character_,
                                                            Family, Common_name)]
  taxa[, `:=`(n_valid = .dm_norm(valid_name), n_old = NA_character_, n_common = .dm_norm(Common_name))]
  taxa[n_common %in% c("", "na"), n_common := NA_character_]
  ## non-taxonomic groups: their codes sit in Species_data too (Detr_grp, Fish_grp...)
  ng <- taxa[grepl("_grp$|_fish$", Valid_code), .(Group_code = Valid_code, Group_name = valid_name, Description.and.examples = valid_name)]
  rg <- dm_db_table(path, "Region"); me <- dm_db_table(path, "Diet_method"); da <- dm_db_table(path, "Collecting_data_codes")
  list(path = path, format = "database", columns = cols, taxa = taxa, groups = ng,
       regions = if (is.null(rg)) data.table() else rg, methods = if (is.null(me)) data.table() else me,
       stages = if (is.null(da)) data.table() else da,
       references = if (!is.null(dd) && "Reference" %in% names(dd)) unique(na.omit(dd$Reference)) else character(0),
       diets = if (is.null(dd)) data.table() else dd)
}

## --- Is a work already in the diet database? ---------------------------------
## The database keeps each reference as a citation ("Authors (year). Title.
## Journal ..."): a work is in it when its DOI is in a citation, or its title
## (at least 25 letters) is in a citation, or a citation's title is in its title.
dm_ref_title <- function(ref) {
  t <- sub("^.*?\\([0-9]{4}[a-z]?\\)[.,:]?\\s*", "", ref, perl = TRUE)   # after "(year)."
  t <- sub("\\.\\s.*$", "", t)                                       # up to the first ". "
  ifelse(nchar(t) >= 15 & t != ref, t, ref)
}
dm_in_database <- function(title, doi = NA, refs = character(0)) {
  n <- max(length(title), length(doi)); out <- data.table(in_database = rep(FALSE, n), db_reference = rep(NA_character_, n))
  refs <- unique(na.omit(refs)); if (!length(refs) || !n) return(out)
  rn <- .dm_ntitle(refs); rt <- .dm_ntitle(dm_ref_title(refs)); rl <- tolower(refs)
  title <- rep_len(title, n); doi <- rep_len(doi, n)
  for (i in seq_len(n)) {
    k <- integer(0)
    d <- .dm_doi(doi[i]); if (!is.na(d) && nchar(d) > 6) k <- which(grepl(d, rl, fixed = TRUE))
    if (!length(k)) { t <- .dm_ntitle(title[i])
      if (!is.na(t) && nchar(t) >= 25) k <- which(grepl(t, rn, fixed = TRUE) | (nchar(rt) >= 25 & vapply(rt, function(z) grepl(z, t, fixed = TRUE), TRUE))) }
    if (length(k)) set(out, i, c("in_database", "db_reference"), list(TRUE, refs[k[1]]))
  }
  out
}
## a PDF: its DOI (first two pages) or the title of a citation of the database
## printed on its first two pages
dm_pdf_in_database <- function(pdf, refs = character(0)) {
  tx <- paste(head(dm_page_text(pdf), 2), collapse = " ")
  d <- regmatches(tx, regexpr("10\\.[0-9]{4,9}/[^[:space:]\"<>]+", tx)); d <- if (length(d)) sub("[.,;)]+$", "", .dm_doi(d)) else NA_character_
  hit <- dm_in_database(NA, d, refs)
  if (!hit$in_database && length(refs)) {
    tn <- .dm_ntitle(tx); rt <- unique(.dm_ntitle(dm_ref_title(na.omit(refs)))); rt <- rt[nchar(rt) >= 25]
    k <- which(vapply(rt, function(z) grepl(z, tn, fixed = TRUE), TRUE))
    if (length(k)) { full <- na.omit(refs)[match(rt[k[1]], .dm_ntitle(dm_ref_title(na.omit(refs))))]; set(hit, 1L, c("in_database", "db_reference"), list(TRUE, full)) }
  }
  hit[, doi := d][]
}

## --- What the database holds -----------------------------------------------
## Records, references, predators and years; per predator the records and
## references, to see where data are thin (candidates for a new search).
dm_db_overview <- function(ref) {
  d <- ref$diets; if (is.null(d) || !nrow(d) || !all(c("Code_predator", "Reference") %in% names(d))) return(NULL)
  y <- suppressWarnings(as.integer(d$End_year %||% d$Beginning_year %||% NA))
  nm <- ref$taxa[, .(Code_predator = Valid_code, predator = valid_name, common = Common_name)]
  per <- d[, .(records = .N, references = uniqueN(Reference), prey = uniqueN(Code_prey),
               last_year = if (all(is.na(suppressWarnings(as.integer(End_year))))) NA_integer_ else max(suppressWarnings(as.integer(End_year)), na.rm = TRUE)),
           by = Code_predator]
  per <- merge(per, unique(nm, by = "Code_predator"), by = "Code_predator", all.x = TRUE)
  setcolorder(per, c("Code_predator", "predator", "common"))
  list(records = nrow(d), references = uniqueN(d$Reference), predators = uniqueN(d$Code_predator), prey = uniqueN(d$Code_prey),
       years = if (all(is.na(y))) c(NA, NA) else range(y, na.rm = TRUE),
       per_predator = per[order(references, records)])
}

## --- The user's own API key -------------------------------------------------
## Written to ~/.Renviron (the user's home folder; R reads it at start), replacing
## an older ANTHROPIC_API_KEY line; NULL removes it. Never to the project.
dm_save_key <- function(key, file = path.expand("~/.Renviron")) {
  x <- if (file.exists(file)) readLines(file, warn = FALSE) else character(0)
  x <- x[!grepl("^\\s*ANTHROPIC_API_KEY\\s*=", x)]
  if (!is.null(key)) x <- c(x, paste0("ANTHROPIC_API_KEY=", key))
  writeLines(x, file); Sys.chmod(file, "600")
  invisible(file)
}

## --- Add validated records to the diet database ------------------------------
## rows: Diets_data rows (dm_data_entry with the database columns). Writes to the
## csv folder (Diets_data.csv, a dated copy kept in backups/ first) or to a SQLite
## copy. An Access file cannot be written from R on macOS/Linux: export the rows
## and append them in Access. References already in the database are left out.
dm_append_database <- function(path, rows, write = FALSE) {
  path <- path.expand(path); ext <- tolower(tools::file_ext(path))
  if (!nrow(rows)) stop("No accepted records to add.")
  if (!"Reference" %in% names(rows)) stop("The records are not in the Diets_data columns: give the diet database (not the metaweb template) in 2 Sources.")
  old <- dm_db_table(path, "Diets_data"); if (is.null(old)) stop("No Diets_data table in ", path)
  have <- unique(.dm_ntitle(na.omit(old$Reference)))
  dup <- .dm_ntitle(rows$Reference) %in% have
  new <- copy(rows[!dup])
  ids <- suppressWarnings(as.integer(old$ID)); start <- if (any(!is.na(ids))) max(ids, na.rm = TRUE) else 0L
  if ("ID" %in% names(new) && nrow(new)) new[, ID := as.character(start + seq_len(.N))]
  for (v in names(new)) set(new, j = v, value = ifelse(is.na(new[[v]]), "", as.character(new[[v]])))
  info <- list(n_new = nrow(new), n_skipped = sum(dup), skipped_refs = unique(rows$Reference[dup]), n_refs = uniqueN(new$Reference),
               first_id = start + 1L, kind = if (dir.exists(path)) "csv" else if (ext %in% c("sqlite", "db", "sqlite3")) "sqlite" else ext, file = NA_character_)
  if (!write || !nrow(new)) return(info)
  if (dir.exists(path)) {
    f <- list.files(path, "^Diets_data(_[A-Za-z]+)?\\.csv$", full.names = TRUE, ignore.case = TRUE)[1]
    bk <- file.path(path, "backups"); dir.create(bk, showWarnings = FALSE)
    file.copy(f, file.path(bk, paste0("Diets_data_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")))
    out <- rbind(old, new, fill = TRUE)[, names(old), with = FALSE]
    fwrite(out, f, na = ""); info$file <- f
  } else if (info$kind == "sqlite") {
    bk <- file.path(dirname(path), "backups"); dir.create(bk, showWarnings = FALSE)
    file.copy(path, file.path(bk, paste0(tools::file_path_sans_ext(basename(path)), "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".", ext)))
    con <- DBI::dbConnect(RSQLite::SQLite(), path); on.exit(DBI::dbDisconnect(con))
    DBI::dbAppendTable(con, "Diets_data", as.data.frame(new[, intersect(names(new), DBI::dbListFields(con, "Diets_data")), with = FALSE]))
    info$file <- path
  } else stop("DietMiner cannot write into an Access file (.accdb) on this computer. Download 'Rows to add to Diets_data (.csv)' and append them in Access, ",
              "or give the database's CSV folder (or its .sqlite copy) in 2 Sources.")
  info
}

## --- Prompt and schema -----------------------------------------------------
.dm_num <- list(type = c("number", "null"))
.dm_int <- list(type = c("integer", "null"))
.dm_str <- list(type = c("string", "null"))
dm_schema <- function() {
  rec <- list(
    predator_as_written = list(type = "string", description = "predator name exactly as printed"),
    predator_scientific = .dm_str,
    prey_as_written = list(type = "string", description = "prey name exactly as printed, in the source's language"),
    prey_english = .dm_str, prey_scientific = .dm_str,
    prey_rank = list(type = c("string", "null"), enum = list("species", "genus", "family", "order", "class", "phylum", "group", "material", NULL)),
    is_subtotal = list(type = "boolean", description = "true when the row is the sum of other rows of the table (e.g. 'Crustacea' above its species)"),
    scale = list(type = c("string", "null"), enum = list("percent", "fraction", NULL), description = "how the diet values are printed"),
    weight = .dm_num, number = .dm_num, sd_number = .dm_num, frequency = .dm_num, iri = .dm_num, volume = .dm_num,
    sia_mean = .dm_num, sia_sd = .dm_num, sia_ci_min = .dm_num, sia_ci_max = .dm_num, presence = .dm_int,
    predator_number = .dm_int, samples_number = .dm_int, sex = .dm_str,
    data_stage = .dm_int, measurement_subject = .dm_str, size_measure = .dm_str,
    min_size_cm = .dm_num, max_size_cm = .dm_num, mean_size_cm = .dm_num,
    method = .dm_int, beginning_year = .dm_int, end_year = .dm_int, region_specific = .dm_str,
    latitude = .dm_num, longitude = .dm_num, min_depth_m = .dm_num, max_depth_m = .dm_num, mean_depth_m = .dm_num,
    season = .dm_str, month = .dm_str,
    page = .dm_int, table = list(type = c("string", "null"), description = "table or figure label, e.g. 'Table 3' or 'Fig. 2'"),
    evidence = list(type = c("string", "null"), description = "the row of the table copied verbatim (or 'figure' when read from a graph)"),
    confidence = list(type = "number", description = "0-1, how sure the reading is"),
    comment = .dm_str)
  study <- list(reference = .dm_str, year_publication = .dm_int, doi_url = .dm_str, language = .dm_str,
                method = .dm_int, beginning_year = .dm_int, end_year = .dm_int, region_specific = .dm_str,
                latitude = .dm_num, longitude = .dm_num, min_depth_m = .dm_num, max_depth_m = .dm_num,
                season = .dm_str, month = .dm_str, n_diet_tables = .dm_int, notes = .dm_str)
  list(type = "object", required = list("study", "records"),
       properties = list(study = list(type = "object", properties = study),
                         records = list(type = "array", items = list(type = "object", properties = rec,
                                        required = list("predator_as_written", "prey_as_written", "confidence")))))
}

## --- Extraction context ----------------------------------------------------
## The instructions sent with the pages: a context file (DietMiner/context/,
## or your own copies), so they can be edited, versioned and compared on an
## answer key. HTML comments in the file are not sent; {{pages}} becomes the
## pages read. Without a file, the built-in v1 text below (dm_prompt_v1).
dm_context_read <- function(file) {
  if (is.null(file) || !nzchar(file) || !file.exists(file)) return(list(text = NULL, id = DM_PROMPT_VERSION, file = NA_character_))
  raw <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  txt <- trimws(gsub("(?s)<!--.*?-->", "", raw, perl = TRUE))
  list(text = txt, id = paste0(sub("\\.[^.]*$", "", basename(file)), "@", substr(digest_md5(txt), 1, 8)), file = file)
}
digest_md5 <- function(x) { f <- tempfile(); writeLines(x, f, useBytes = TRUE); on.exit(unlink(f)); unname(tools::md5sum(f)) }
dm_context_files <- function(dirs) { f <- unlist(lapply(dirs[dir.exists(dirs)], list.files, pattern = "\\.md$", full.names = TRUE)); f[order(basename(f))] }
dm_prompt <- function(pages_label = "", extra = "", context = NULL) {
  ctx <- if (is.list(context)) context else dm_context_read(context)
  body <- if (is.null(ctx$text)) dm_prompt_v1(pages_label) else gsub("{{pages}}", pages_label, ctx$text, fixed = TRUE)
  paste0(body, if (nzchar(extra)) paste0("\n", extra) else "")
}
dm_prompt_v1 <- function(pages_label = "", extra = "") {
  paste0(
"You extract diet data of marine predators from a scientific source (paper, report, thesis, grey literature) for a trophic database of the Mediterranean Sea. ",
"The source may be old, scanned, and in any language (Spanish, Catalan, Italian, French, Greek, Croatian, Turkish, Arabic, Portuguese, German, English...).\n\n",
"Pages given: ", pages_label, ".\n\n",
"RECORDS. One record per predator (or predator subgroup: size class, sex, season, area, year) x prey x table. Read EVERY diet table and every diet figure with values. ",
"Copy names exactly as printed (predator_as_written, prey_as_written); give the English name (prey_english) and the scientific name in current use (prey_scientific, predator_scientific) only when you are sure; ",
"for vague names (e.g. 'peces', 'crostacei n.i.', 'd\u00e9bris') give the lowest rank you are sure of and prey_rank = 'group' or 'material'. Never guess a species from a common name that could be several species.\n",
"VALUES. Only values printed in the source. Do not calculate, do not fill gaps. weight = % by weight (W), number = % by number (N), frequency = % frequency of occurrence (F, FO), iri = %IRI (if only IRI is printed, put it in iri and say so in comment), volume = % volume; ",
"sia_* = mixing-model diet proportions (0-1). Set scale = 'fraction' when the table prints 0-1 instead of %. presence = 1 when the prey is only listed as present. ",
"Rows that are sums of other rows (higher taxa above their species, totals): is_subtotal = true. Skip the 'Total' row and rows of empty stomachs.\n",
"CONTEXT per record (use the study values when the table does not say): predator_number = stomachs analysed (with food if stated), samples_number = prey items counted, sex, data_stage ",
"(0 unknown, 1 adults and juveniles, 2 adults, 3 juveniles, 4 larvae), size_measure (TL, FL, LJFL, DW, SAL, CL, AL, BD, ML, CW...), sizes in cm (convert mm to cm), ",
"method (0 unknown, 1 stable isotopes, 2 visual observations, 3 stomach content, 4 others, 5 metabarcoding), beginning_year/end_year of sampling, region_specific = place name as written, ",
"latitude/longitude in decimal degrees only if printed, depths in m, season (1 winter, 2 spring, 3 summer, 4 autumn, 5 year-round; combinations as '1;2'), month (1-12, 13 year-round; combinations as '2;4').\n",
"TRACE. page = page number of the PDF file (1 = first page of the file), table = table/figure label, evidence = the table row copied verbatim with its numbers ('figure' if read from a graph), ",
"confidence 0-1 (values read from figures at most 0.5; uncertain names or blurred scans lower). comment = anything a curator must know (units, pooled groups, translation doubts).\n",
"STUDY: the reference as a full citation, year of publication, DOI or URL if printed, language, and the sampling context shared by the tables.\n",
"If the pages hold no diet data, return an empty records list and say why in study.notes.", if (nzchar(extra)) paste0("\n", extra) else "")
}

## --- PDF helpers -------------------------------------------------------------
dm_pages <- function(pdf) pdftools::pdf_info(pdf)$pages
## "1-5, 8, 10-12" -> integers (NULL or "" = all)
dm_parse_pages <- function(x, n) {
  if (is.null(x) || !nzchar(trimws(x))) return(seq_len(n))
  p <- unlist(lapply(strsplit(gsub(" ", "", x), ",")[[1]], function(s) {
    if (grepl("-", s)) { r <- as.integer(strsplit(s, "-")[[1]]); seq(r[1], r[2]) } else as.integer(s) }))
  sort(unique(p[!is.na(p) & p >= 1 & p <= n]))
}
dm_chunks <- function(pages, size) split(pages, ceiling(seq_along(pages) / max(1, size)))
dm_page_text <- function(pdf) tryCatch(pdftools::pdf_text(pdf), error = function(e) character(0))
dm_page_png <- function(pdf, page, dpi = 130, file = tempfile(fileext = ".png")) {
  bm <- pdftools::pdf_render_page(pdf, page = page, dpi = dpi)
  png::writePNG(bm, file); file
}
.dm_subset <- function(pdf, pages) { f <- tempfile(fileext = ".pdf"); qpdf::pdf_subset(pdf, pages = pages, output = f); f }

## --- Engines ---------------------------------------------------------------
.dm_json_from_text <- function(s) {
  s <- gsub("^```(json)?|```$", "", trimws(s))
  i <- regexpr("\\{", s); j <- max(gregexpr("\\}", s)[[1]])
  if (i < 0 || j < i) stop("the model did not return JSON")
  jsonlite::fromJSON(substr(s, i, j), simplifyVector = FALSE)
}
## Claude: the PDF pages as a document, answer forced through a tool whose
## input is the JSON schema (always valid JSON)
dm_call_claude <- function(pdf, pages, prompt, model = DM_CLAUDE_MODELS[1], key = Sys.getenv("ANTHROPIC_API_KEY"),
                           max_tokens = 32000, schema = dm_schema(), tool = "record_diet_data") {
  if (!nzchar(key)) stop("No Claude API key: set ANTHROPIC_API_KEY or type it in the app.")
  f <- .dm_subset(pdf, pages); on.exit(unlink(f))
  doc <- list(type = "document", source = list(type = "base64", media_type = "application/pdf", data = base64enc::base64encode(f)))
  body <- list(model = model, max_tokens = max_tokens, temperature = 0,
               tools = list(list(name = tool, description = "Record the diet data read from the source.", input_schema = schema)),
               tool_choice = list(type = "tool", name = tool),
               messages = list(list(role = "user", content = list(doc, list(type = "text", text = prompt)))))
  req <- httr2::request("https://api.anthropic.com/v1/messages") |>
    httr2::req_headers(`x-api-key` = key, `anthropic-version` = "2023-06-01", `content-type` = "application/json") |>
    httr2::req_body_json(body, auto_unbox = TRUE, null = "null") |>
    httr2::req_timeout(900) |> httr2::req_error(is_error = function(r) FALSE) |>
    httr2::req_retry(max_tries = 3, is_transient = function(r) httr2::resp_status(r) %in% c(429, 500, 502, 503, 529))
  r <- httr2::req_perform(req)
  out <- httr2::resp_body_json(r, simplifyVector = FALSE)
  if (httr2::resp_status(r) >= 400) stop("Claude API ", httr2::resp_status(r), ": ", out$error$message %||% "error")
  tu <- Filter(function(b) identical(b$type, "tool_use"), out$content)
  if (!length(tu)) stop("Claude returned no data")
  list(json = tu[[1]]$input, stop = out$stop_reason, usage = out$usage, model = out$model)
}
## Ollama (local): page text, and page images for scanned pages (vision
## model, e.g. qwen2.5vl, llama3.2-vision, gemma3)
dm_call_ollama <- function(pdf, pages, prompt, model, url = "http://localhost:11434", images = "auto",
                           schema = dm_schema(), dpi = 130, text = NULL) {
  tx <- if (is.null(text)) dm_page_text(pdf) else text
  pt <- tx[pages]; scanned <- nchar(gsub("[[:space:]]", "", pt)) < 200
  use_img <- identical(images, TRUE) || (identical(images, "auto") && any(scanned))
  txt <- paste0(prompt, "\n\nTEXT OF THE PAGES (from the PDF; scanned pages may have no text, then read the images):\n",
                paste(sprintf("--- page %d ---\n%s", pages, pt), collapse = "\n"),
                "\n\nAnswer with JSON only, following this schema:\n", jsonlite::toJSON(schema, auto_unbox = TRUE, null = "null"))
  msg <- list(role = "user", content = txt)
  if (use_img) msg$images <- lapply(pages, function(p) { f <- dm_page_png(pdf, p, dpi); on.exit(unlink(f)); base64enc::base64encode(f) })
  body <- list(model = model, messages = list(msg), stream = FALSE, format = schema, options = list(temperature = 0, num_ctx = 32768))
  r <- httr2::request(paste0(sub("/+$", "", url), "/api/chat")) |> httr2::req_body_json(body, auto_unbox = TRUE, null = "null") |>
    httr2::req_timeout(3600) |> httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform()
  out <- httr2::resp_body_json(r, simplifyVector = FALSE)
  if (httr2::resp_status(r) >= 400) stop("Ollama ", httr2::resp_status(r), ": ", out$error %||% "error")
  list(json = .dm_json_from_text(out$message$content), stop = if (isTRUE(out$done)) "end" else "cut",
       usage = list(input_tokens = out$prompt_eval_count, output_tokens = out$eval_count), model = model, images = use_img)
}
dm_ollama_models <- function(url = "http://localhost:11434") {
  r <- tryCatch(httr2::request(paste0(sub("/+$", "", url), "/api/tags")) |> httr2::req_timeout(5) |> httr2::req_perform(), error = function(e) NULL)
  if (is.null(r)) return(character(0))
  vapply(httr2::resp_body_json(r)$models, function(m) m$name, "")
}

## --- Extraction of one source ------------------------------------------------
## Runs the engine on page chunks, keeps every answer (raw/<chunk>.json) and
## returns list(study, records = data.table, log).
.dm_rec_dt <- function(recs) {
  if (!length(recs)) return(data.table())
  rbindlist(lapply(recs, function(r) as.data.table(lapply(r, function(v) if (is.null(v)) NA else if (is.list(v)) paste(unlist(v), collapse = ";") else v))), fill = TRUE)
}
dm_extract <- function(pdf, engine = c("claude", "ollama"), pages = NULL, chunk = 8, model = NULL, key = Sys.getenv("ANTHROPIC_API_KEY"),
                       url = "http://localhost:11434", images = "auto", save_dir = NULL, progress = NULL, extra = "", context = NULL) {
  engine <- match.arg(engine)
  ctx <- dm_context_read(context)                                  # the instructions used (file and version) go to the log
  n <- dm_pages(pdf); pg <- if (is.null(pages)) seq_len(n) else pages
  tx <- dm_page_text(pdf)
  ch <- dm_chunks(pg, chunk); studies <- list(); recs <- list(); log <- list()
  for (k in seq_along(ch)) {
    p <- ch[[k]]; lab <- if (length(p) > 1) sprintf("%d-%d of %d", min(p), max(p), n) else sprintf("%d of %d", p, n)
    if (is.function(progress)) progress(k / length(ch), sprintf("pages %s", lab))
    pr <- dm_prompt(paste0(lab, "; page numbers in the records are those of the whole file, so the first page given here is page ", min(p)), extra, ctx)
    t0 <- Sys.time()
    res <- tryCatch(if (engine == "claude") dm_call_claude(pdf, p, pr, model %||% DM_CLAUDE_MODELS[1], key)
                    else dm_call_ollama(pdf, p, pr, model, url, images, text = tx),
                    error = function(e) list(error = conditionMessage(e)))
    log[[k]] <- data.table(chunk = k, pages = lab, engine = engine, model = res$model %||% model %||% "", ok = is.null(res$error),
                           error = res$error %||% "", cut = identical(res$stop, "max_tokens") || identical(res$stop, "cut"),
                           in_tokens = res$usage$input_tokens %||% NA, out_tokens = res$usage$output_tokens %||% NA,
                           n_records = length(res$json$records %||% list()), seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs"))),
                           time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), prompt = ctx$id)
    if (!is.null(save_dir)) { dir.create(file.path(save_dir, "raw"), recursive = TRUE, showWarnings = FALSE)
      jsonlite::write_json(list(pages = p, engine = engine, result = res$json %||% NULL, error = res$error %||% NULL),
                           file.path(save_dir, "raw", sprintf("%s_chunk%02d.json", format(Sys.time(), "%Y%m%d%H%M%S"), k)), auto_unbox = TRUE, null = "null", pretty = TRUE) }
    if (!is.null(res$json)) {
      studies[[length(studies) + 1]] <- res$json$study
      r <- .dm_rec_dt(res$json$records); if (nrow(r)) { r[, `:=`(chunk = k, engine = engine, model = res$model %||% model %||% "")]; recs[[length(recs) + 1]] <- r }
    }
  }
  ## study: first non-empty value of each field over the chunks
  st <- list(); for (s in studies) for (nm in names(s)) if (is.null(st[[nm]]) && !is.null(s[[nm]]) && !identical(s[[nm]], "")) st[[nm]] <- s[[nm]]
  rec <- rbindlist(recs, fill = TRUE)
  if (nrow(rec)) rec[, rec_id := sprintf("r%04d", seq_len(.N))]
  list(study = st, records = rec, log = rbindlist(log, fill = TRUE))
}

## --- Codes -------------------------------------------------------------------
## Template-style code for a new name: Genu_spe (species), Genu_gns (genus)
dm_new_code <- function(sci, genus_suffix = "gns") {
  w <- strsplit(trimws(gsub("[^A-Za-z ]", " ", sci)), " +")[[1]]
  if (!length(w) || !nzchar(w[1])) return(NA_character_)
  g <- paste0(toupper(substr(w[1], 1, 1)), tolower(substr(w[1], 2, 4)))
  if (length(w) >= 2 && !tolower(w[2]) %in% c("sp", "spp")) paste0(g, "_", tolower(substr(w[2], 1, 3))) else paste0(g, "_", genus_suffix)
}
## keyword rules for the non-taxonomic groups (English names)
DM_GROUP_RULES <- list(
  Detr_grp = "detritus", Orgm_grp = "organic matter|faecal|fecal|plant debris|posidonia (leaves|debris|remains)",
  Inor_grp = "sand|stone|pebble|sediment|inorganic", Mipl_grp = "microplastic", Mapl_grp = "macroplastic", Plas_grp = "plastic",
  Fwas_grp = "fishing (line|net|gear|hook)|hook|fishing waste", Anth_grp = "anthropogenic|litter|garbage|waste",
  Mefi_grp = "mesopelagic fish|myctophid", Pefi_grp = "pelagic fish", Befi_grp = "benthic fish", Deme_fish = "demersal fish",
  Fish_grp = "(?<!jelly|cuttle|star|shell|cray|silver)fish(es)?\\b|\\bteleost|osteichthy", Elas_grp = "elasmobranch|\\bsharks?\\b|\\brays?\\b|\\bskates?\\b",
  Pcep_grp = "pelagic cephalopod", Bcep_grp = "benthic cephalopod", Shri_grp = "shrimp|natantia", Bdec_grp = "benthic decapod",
  Pdec_grp = "pelagic decapod", Zoop_grp = "zooplankton|gelatinous|jellyfish|medus|siphonophor|ctenophor|\\bsalps?\\b", Phyt_grp = "phytoplankton|diatom", Prim_grp = "alga|seagrass|plant",
  Para_grp = "parasite", Eggs_grp = "eggs", Unid_grp = "unidentified|unknown|digested|amorphous|remains|n\\.?i\\.?$", Inve_grp = "invertebrate")
## "fish" as a whole word only: jellyfish, cuttlefish, starfish, shellfish, crayfish and
## silverfish are not fish; "ray" not inside gray or spray (rules read with perl = TRUE)
.dm_group <- function(eng, groups) {
  e <- tolower(paste(eng, collapse = " ")); if (!nzchar(e) || is.na(e)) return(NA_character_)
  for (cd in names(DM_GROUP_RULES)) if (grepl(DM_GROUP_RULES[[cd]], e, perl = TRUE)) {
    if (!nrow(groups) || !"Group_code" %in% names(groups) || cd %in% groups$Group_code) return(cd) }
  NA_character_
}
## one name -> code; match: valid name, old name, genus, group, new (proposed)
dm_code_one <- function(sci, written = NA, eng = NA, rank = NA, ref) {
  tx <- ref$taxa; nm <- .dm_norm(sci %||% "")
  hit <- function(n, col, how) {
    if (is.na(n) || !nzchar(n) || n == "na" || !nrow(tx) || !col %in% names(tx)) return(NULL)
    k <- which(tx[[col]] == n); if (length(k)) list(code = tx$Valid_code[k[1]], match = how, name = tx$valid_name[k[1]]) }
  if (nzchar(nm) && nrow(tx)) {
    for (h in list(hit(nm, "n_valid", "name"), hit(nm, "n_old", "old name"))) if (!is.null(h)) return(h)
    g <- strsplit(nm, " ")[[1]][1]
    k <- which(tx$n_valid == g & grepl("_gns$", tx$Valid_code))
    if (length(k) && length(strsplit(nm, " ")[[1]]) == 1) return(list(code = tx$Valid_code[k[1]], match = "genus", name = tx$valid_name[k[1]]))
  }
  ## the name as printed or its English name: scientific, old or common name of the codes
  nn <- c(`name as written` = .dm_norm(written %||% ""), `English name` = .dm_norm(eng %||% ""))
  for (j in seq_along(nn)) for (col in c("n_valid", "n_old", "n_common")) {
    h <- hit(nn[[j]], col, if (col == "n_common") "common name" else names(nn)[j]); if (!is.null(h)) return(h) }
  gcode <- if (!is.na(rank) && rank %in% c("group", "material") || !nzchar(nm)) .dm_group(c(eng, written), ref$groups) else NA_character_
  if (!is.na(gcode)) return(list(code = gcode, match = "group", name = gcode))
  if (nzchar(nm)) {
    ## a family, order... not in the codes: no code is made up (the curator picks one)
    if (!is.na(rank) && rank %in% c("family", "order", "class", "phylum")) return(list(code = NA_character_, match = "higher taxon", name = sci))
    ## species or genus not in the codes: propose a code in the template's style, flagged
    return(list(code = dm_new_code(sci, if (identical(ref$format, "database")) "spe" else "gns"), match = "new", name = sci))
  }
  gcode <- .dm_group(c(eng, written), ref$groups)
  if (!is.na(gcode)) return(list(code = gcode, match = "group", name = gcode))
  list(code = NA_character_, match = "none", name = NA_character_)
}
dm_codes <- function(rec, ref) {
  if (!nrow(rec)) return(rec)
  for (who in c("prey", "predator")) {
    sci <- rec[[paste0(who, "_scientific")]] %||% rep(NA, nrow(rec))
    wr <- rec[[paste0(who, "_as_written")]]
    eng <- if (who == "prey") rec$prey_english else rep(NA, nrow(rec))
    rk <- if (who == "prey") (rec$prey_rank %||% rep(NA, nrow(rec))) else rep("species", nrow(rec))
    key <- paste(sci, wr, eng, rk, sep = "\r")
    u <- unique(key)
    res <- lapply(u, function(z) { p <- strsplit(z, "\r", fixed = TRUE)[[1]]; p[p == "NA"] <- NA
      dm_code_one(p[1], p[2], p[3], p[4], ref) })
    m <- match(key, u)
    ## keep codes a curator already set
    old_code <- rec[[paste0(who, "_code")]]; old_match <- rec[[paste0(who, "_match")]]
    new_code <- vapply(res, function(x) x$code %||% NA_character_, "")[m]; new_match <- vapply(res, function(x) x$match, "")[m]
    if (!is.null(old_code)) { keep <- !is.na(old_match) & old_match == "curator"; new_code[keep] <- old_code[keep]; new_match[keep] <- "curator" }
    set(rec, j = paste0(who, "_code"), value = new_code); set(rec, j = paste0(who, "_match"), value = new_match)
  }
  rec
}

## --- Validation --------------------------------------------------------------
## Adds: flags (text), severity (ok / warn / error), found_on_page (values of
## the record printed on its page, for PDFs with a text layer).
dm_validate <- function(rec, study = list(), text = NULL, box = c(-6.5, 37, 30, 46.5), ref = NULL) {
  if (!nrow(rec)) return(rec)
  for (v in c(DM_PCT, DM_SIA, "sd_number", "predator_number", "samples_number", "min_size_cm", "max_size_cm", "mean_size_cm",
              "beginning_year", "end_year", "latitude", "longitude", "min_depth_m", "max_depth_m", "mean_depth_m", "confidence", "page", "method", "data_stage", "presence"))
    if (v %in% names(rec)) set(rec, j = v, value = suppressWarnings(as.numeric(rec[[v]]))) else set(rec, j = v, value = NA_real_)
  for (v in c("scale", "is_subtotal", "season", "month", "table", "evidence", "sex")) if (!v %in% names(rec)) set(rec, j = v, value = NA)
  rec[, is_subtotal := as.logical(is_subtotal) %in% TRUE]
  ## fractions -> %
  fr <- which(rec$scale %in% "fraction")
  if (length(fr)) for (v in DM_PCT) { x <- rec[[v]]; x[fr] <- x[fr] * 100; set(rec, j = v, value = x) }
  rec[fr, scale := "percent (converted from fraction)"]
  fl <- vector("list", nrow(rec)); sev <- rep(0L, nrow(rec))
  add <- function(i, msg, s) { for (k in i) { fl[[k]] <<- c(fl[[k]], msg); sev[k] <<- max(sev[k], s) } }
  for (v in DM_PCT) { x <- rec[[v]]; add(which(!is.na(x) & (x < 0 | x > 100)), paste(v, "outside 0-100"), 2L) }
  for (v in DM_SIA) { x <- rec[[v]]; add(which(!is.na(x) & (x < 0 | x > 1)), paste(v, "outside 0-1"), 2L) }
  nv <- rowSums(!is.na(as.matrix(rec[, c(DM_PCT, "sia_mean", "presence"), with = FALSE])))
  add(which(nv == 0), "no diet value", 2L)
  add(which(is.na(rec$prey_code)), "prey without code", 2L)
  add(which(rec$prey_match %in% "new"), "new prey code (not in the template): check the name", 1L)
  add(which(rec$prey_match %in% "higher taxon"), "prey is a higher taxon that is not in the codes: pick its code", 2L)
  add(which(is.na(rec$predator_code)), "predator without code", 2L)
  add(which(rec$predator_match %in% "new"), "new predator code (not in the template)", 1L)
  add(which(!is.na(rec$predator_number) & (rec$predator_number <= 0 | rec$predator_number != round(rec$predator_number))), "predator_number not a positive whole number", 2L)
  py <- suppressWarnings(as.numeric(study$year_publication %||% NA)); py <- if (is.na(py)) as.numeric(format(Sys.Date(), "%Y")) else py
  for (v in c("beginning_year", "end_year")) add(which(!is.na(rec[[v]]) & (rec[[v]] < 1850 | rec[[v]] > py)), paste(v, "not between 1850 and the publication year"), 2L)
  add(which(!is.na(rec$beginning_year) & !is.na(rec$end_year) & rec$beginning_year > rec$end_year), "beginning_year after end_year", 2L)
  add(which(!is.na(rec$longitude) & (rec$longitude < box[1] | rec$longitude > box[2])) , "longitude outside the Mediterranean", 1L)
  add(which(!is.na(rec$latitude) & (rec$latitude < box[3] | rec$latitude > box[4])), "latitude outside the Mediterranean", 1L)
  add(which(!is.na(rec$min_depth_m) & !is.na(rec$max_depth_m) & rec$min_depth_m > rec$max_depth_m), "min depth > max depth", 2L)
  add(which(!is.na(rec$min_size_cm) & !is.na(rec$max_size_cm) & rec$min_size_cm > rec$max_size_cm), "min size > max size", 2L)
  ok_m <- if (!is.null(ref) && NROW(ref$methods) && "Code_diet" %in% names(ref$methods)) c(0, as.numeric(ref$methods$Code_diet)) else 0:5
  ok_d <- if (!is.null(ref) && NROW(ref$stages) && "Code_data" %in% names(ref$stages)) as.numeric(ref$stages$Code_data) else 0:4
  add(which(!is.na(rec$method) & !rec$method %in% ok_m), paste0("method code not in the template's list (", paste(ok_m, collapse = ", "), ")"), 2L)
  add(which(!is.na(rec$data_stage) & !rec$data_stage %in% ok_d), paste0("life-stage code not in the template's list (", paste(ok_d, collapse = ", "), ")"), 2L)
  if (identical(ref$format, "database")) {
    ## the database table keeps %W, %V, %F (Ocurrence): a record with only %N, %IRI or SIA has no column there
    only <- rowSums(!is.na(as.matrix(rec[, c("weight", "volume", "frequency"), with = FALSE]))) == 0 & nv > 0
    add(which(only), "only %N, %IRI, SIA or presence: the database has no column for them (kept in DietMiner_details of the export)", 1L)
  }
  add(which(!is.na(rec$season) & !grepl("^[1-5](;[1-5])*$", rec$season)), "season not 1-5 or combinations '1;2'", 1L)
  add(which(!is.na(rec$month) & !grepl("^([1-9]|1[0-3])(;([1-9]|1[0-3]))*$", rec$month)), "month not 1-13 or combinations", 1L)
  add(which(!is.na(rec$confidence) & rec$confidence < 0.6), "low confidence of the reading", 1L)
  add(which(rec$evidence %in% "figure"), "read from a figure", 1L)
  ## sums per diet (predator subgroup x table), subtotal rows left out
  ## a table running over two pages is one diet; without a table label, the page
  rec[, diet_key := paste(predator_as_written, ifelse(is.na(table) | !nzchar(table), paste0("page ", page), table), sex, min_size_cm, max_size_cm, season, sep = "|")]
  for (v in c("weight", "number", "volume", "iri")) {
    s <- rec[!is_subtotal & !is.na(get(v)) & get(v) >= 0 & get(v) <= 100, .(s = sum(get(v)), n = .N), by = diet_key]   # misread values (out of range) left out
    bad <- s[n >= 3 & (s < 90 | s > 110)]
    if (nrow(bad)) for (b in seq_len(nrow(bad)))
      add(which(rec$diet_key == bad$diet_key[b] & !is.na(rec[[v]])), sprintf("%s of this diet sums to %.0f%% (expected ~100: missing rows, subtotals or a partial table?)", v, bad$s[b]), 1L)
  }
  s <- rec[!is.na(sia_mean), .(s = sum(sia_mean), n = .N), by = diet_key][n >= 2 & abs(s - 1) > 0.1]
  for (b in seq_len(nrow(s))) add(which(rec$diet_key == s$diet_key[b] & !is.na(rec$sia_mean)), sprintf("SIA proportions sum to %.2f", s$s[b]), 1L)
  ## duplicates
  d <- duplicated(rec[, .(diet_key, prey_as_written, weight, number, frequency, iri)]) & !is.na(rec$prey_as_written)
  add(which(d), "duplicate of another record", 1L)
  ## values printed on the page (PDF text layer)
  rec[, found_on_page := NA]
  if (length(text)) {
    pg <- as.integer(rec$page)
    fmt <- function(x) unique(c(format(x, trim = TRUE), sprintf("%.1f", x), sprintf("%.2f", x), sub("\\.", ",", sprintf("%.1f", x)), sub("\\.", ",", sprintf("%.2f", x)), sub("\\.", ",", format(x, trim = TRUE))))
    fop <- vapply(seq_len(nrow(rec)), function(i) {
      if (is.na(pg[i]) || pg[i] < 1 || pg[i] > length(text)) return(NA)
      t <- text[pg[i]]; if (nchar(gsub("[[:space:]]", "", t)) < 200) return(NA)        # scanned page: no text layer
      vals <- unlist(rec[i, c(DM_PCT, "predator_number"), with = FALSE]); vals <- vals[!is.na(vals) & !grepl("converted", rec$scale[i] %||% "")]
      if (!length(vals)) return(NA)
      all(vapply(vals, function(x) any(vapply(fmt(x), function(f) grepl(f, t, fixed = TRUE), TRUE)), TRUE))
    }, NA)
    rec[, found_on_page := fop]
    add(which(rec$found_on_page %in% FALSE), "a value is not printed on its page (check the reading or the page number)", 1L)
  }
  rec[, flags := vapply(fl, function(x) if (length(x)) paste(unique(x), collapse = "; ") else "", "")]
  rec[, severity := c("ok", "warn", "error")[sev + 1L]]
  if (!"status" %in% names(rec)) rec[, status := "pending"]
  rec[]
}

## --- Second reading --------------------------------------------------------
dm_verify <- function(pdf, rec, engine = "claude", model = NULL, key = Sys.getenv("ANTHROPIC_API_KEY"), url = "http://localhost:11434", chunk = 8) {
  if (!nrow(rec)) return(rec)
  sch <- list(type = "object", required = list("checks"), properties = list(checks = list(type = "array", items = list(type = "object",
    properties = list(rec_id = list(type = "string"), verdict = list(type = "string", enum = list("agree", "wrong", "unsure")),
                      field = .dm_str, correct_value = .dm_str, note = .dm_str), required = list("rec_id", "verdict")))))
  out <- list()
  for (p in unique(na.omit(as.integer(rec$page)))) {
    pp <- p; r <- rec[as.integer(page) == pp]
    tb <- r[, .(rec_id, predator_as_written, prey_as_written, table, weight, number, frequency, iri, volume, sia_mean, predator_number)]
    pr <- paste0("Check these diet records against page ", pp, " of the source (the page is given). For each record say 'agree' if every value and name matches the page, ",
                 "'wrong' with the field and its correct value if one is misread, or 'unsure' if the page cannot confirm it.\nRECORDS (JSON):\n",
                 jsonlite::toJSON(tb, na = "null"))
    res <- tryCatch(if (engine == "claude") dm_call_claude(pdf, pp, pr, model %||% DM_CLAUDE_MODELS[1], key, 8000, sch, "check_records")
                    else dm_call_ollama(pdf, pp, pr, model, url, "auto", sch), error = function(e) NULL)
    if (!is.null(res)) out[[length(out) + 1]] <- .dm_rec_dt(res$json$checks)
  }
  ch <- rbindlist(out, fill = TRUE)
  rec[, c("verdict", "verdict_note") := list(NA_character_, NA_character_)]
  if (nrow(ch)) {
    ch[, note := trimws(paste(ifelse(is.na(field), "", paste0(field, " -> ", correct_value)), ifelse(is.na(note), "", note)))]
    ch <- unique(ch, by = "rec_id")
    rec[ch, on = "rec_id", `:=`(verdict = i.verdict, verdict_note = i.note)]
  }
  rec[]
}

## --- DATA_ENTRY rows ---------------------------------------------------------
dm_data_entry <- function(rec, study = list(), meta = list(), columns = DM_COLUMNS) {
  if (!nrow(rec)) return(as.data.table(setNames(replicate(length(columns), character(0), simplify = FALSE), columns)))
  g <- function(v, s = NULL) { x <- if (v %in% names(rec)) rec[[v]] else rep(NA, nrow(rec)); if (!is.null(s) && !is.null(study[[s]])) x[is.na(x)] <- study[[s]]; x }
  cm <- trimws(paste0(ifelse(is.na(g("comment")), "", paste0(g("comment"), ". ")),
                      sprintf("DietMiner: prey as written '%s'; predator as written '%s'; page %s%s; confidence %s; %s %s",
                              g("prey_as_written"), g("predator_as_written"), g("page"), ifelse(is.na(g("table")), "", paste0(", ", g("table"))),
                              g("confidence"), g("engine"), g("model"))))
  cc <- trimws(paste0(ifelse(nzchar(g("flags") %||% ""), paste0("Checks: ", g("flags"), ". "), ""),
                      ifelse(is.na(g("verdict")), "", paste0("Second reading: ", g("verdict"), ifelse(is.na(g("verdict_note")) | !nzchar(g("verdict_note")), "", paste0(" (", g("verdict_note"), ")")), ". ")),
                      ifelse(is.na(g("curator_note")), "", g("curator_note"))))
  if ("%_weight_prey" %in% columns) {                 # the group's diet database (Diets_data)
    v <- list(ID = NA, Code_predator = g("predator_code"), Code_prey = g("prey_code"), `%_weight_prey` = g("weight"), `%_volume_prey` = g("volume"),
              `%_both_prey` = NA, Ocurrence = g("frequency"), Data = g("data_stage"), Method = g("method", "method"),
              Beginning_year = g("beginning_year", "beginning_year"), End_year = g("end_year", "end_year"), Region = meta$region_0 %||% NA,
              Reference = meta$reference %||% study$reference %||% NA)
    out <- as.data.table(lapply(columns, function(cn) { x <- v[[cn]]; if (is.null(x)) rep(NA, nrow(rec)) else rep_len(x, nrow(rec)) }))
    setnames(out, columns); return(out)
  }
  v <- list(
    Code_predator = g("predator_code"), Code_prey = g("prey_code"), predator_number = g("predator_number"), samples_number = g("samples_number"),
    Sex = g("sex"), WEIGHT = g("weight"), NUMBER = g("number"), `SD Number` = g("sd_number"), FREQUENCY = g("frequency"), IRI = g("iri"),
    VOLUME = g("volume"), Mean_SIA_MixedModels = g("sia_mean"), SD_SIA_MixedModels = g("sia_sd"), `95%CI_Min_SIA_MixedModels` = g("sia_ci_min"),
    `95%CI_Max_SIA_MixedModels` = g("sia_ci_max"), `Presence_(no_number_data)` = g("presence"), Data = g("data_stage"),
    Measurement_subject = g("measurement_subject"), `Size_measure (cm)` = g("size_measure"), `Min_Size (cm)` = g("min_size_cm"),
    `Max_Size (cm)` = g("max_size_cm"), `Mean_Size (cm)` = g("mean_size_cm"), Method = g("method", "method"),
    Beginning_year = g("beginning_year", "beginning_year"), End_year = g("end_year", "end_year"), Region_specific = g("region_specific", "region_specific"),
    Latitude = g("latitude", "latitude"), Longitude = g("longitude", "longitude"), `Min_depth (m)` = g("min_depth_m", "min_depth_m"),
    `Max_depth (m)` = g("max_depth_m", "max_depth_m"), `Mean_depth (m)` = g("mean_depth_m"),
    Region_0 = meta$region_0 %||% NA, Region_1 = meta$region_1 %||% NA, Region_2 = meta$region_2 %||% NA,
    Season = g("season", "season"), Month = g("month", "month"), Comments = cm,
    Reference = meta$reference %||% study$reference %||% NA, URL = meta$url %||% study$doi_url %||% NA,
    Person_adding_data = paste0(meta$person %||% "", " (DietMiner)"), `Year of publication` = meta$year %||% study$year_publication %||% NA,
    `pdf (yes/no)` = "yes", Person_correcting_data = meta$curator %||% NA, Correction_comments = cc)
  out <- as.data.table(lapply(columns, function(cn) { k <- if (cn %in% names(v)) cn else trimws(cn); x <- v[[k]]; if (is.null(x)) rep(NA, nrow(rec)) else rep_len(x, nrow(rec)) }))
  setnames(out, columns); out
}
## New codes in the Taxonomic_codes layout (to add to the template after a WoRMS check)
dm_new_codes <- function(rec) {
  a <- rbind(rec[prey_match %in% "new", .(Valid_code = prey_code, valid_name = prey_scientific, written = prey_as_written)],
             rec[predator_match %in% "new", .(Valid_code = predator_code, valid_name = predator_scientific, written = predator_as_written)])
  unique(a[!is.na(Valid_code)], by = "Valid_code")[, `:=`(Old_name = valid_name, Old_Code_species = Valid_code, WORMS_status = "to check in WoRMS")][]
}
dm_export_xlsx <- function(file, de, newc, ref_row, log, details = NULL, sheet = "DATA_ENTRY") {
  x <- stats::setNames(list(de), sheet)
  x <- c(x, list(New_taxonomic_codes = newc, Reference_list = ref_row))
  if (!is.null(details) && nrow(details)) x$DietMiner_details <- details
  x$DietMiner_log <- log
  writexl::write_xlsx(x, file, format_headers = TRUE)
}
## Every field of the records, row by row with the exported rows (values the
## database table has no column for, the page, the evidence, the checks)
dm_details <- function(rec) {
  keep <- intersect(c("predator_code", "prey_code", "predator_as_written", "prey_as_written", "prey_scientific", "weight", "number", "frequency", "iri",
                      "volume", "sia_mean", "sia_sd", "presence", "predator_number", "samples_number", "sex", "min_size_cm", "max_size_cm", "size_measure",
                      "season", "month", "region_specific", "page", "table", "evidence", "confidence", "flags", "verdict", "verdict_note", "curator_note",
                      "engine", "model"), names(rec))
  rec[, keep, with = FALSE]
}

## --- Library: one folder per source ------------------------------------------
dm_source_id <- function(file) paste0(gsub("[^A-Za-z0-9]+", "_", sub("\\.pdf$", "", basename(file), ignore.case = TRUE)) |> substr(1, 50), "_",
                                      format(Sys.time(), "%Y%m%d%H%M%S"), "_", paste(sample(c(letters, 0:9), 4, TRUE), collapse = ""))   # unique even within one second
dm_save <- function(dir, state) { dir.create(dir, recursive = TRUE, showWarnings = FALSE); saveRDS(state, file.path(dir, "state.rds")) }
dm_load <- function(dir) {
  f <- file.path(dir, "state.rds"); if (!file.exists(f)) return(NULL)
  s <- readRDS(f)
  for (k in c("records", "log")) s[[k]] <- if (is.null(s[[k]])) data.table() else setalloccol(as.data.table(s[[k]]))   # tables read from disk need room for new columns
  s
}
dm_library <- function(lib) {
  d <- list.dirs(lib, recursive = FALSE); if (!length(d)) return(data.table())
  out <- rbindlist(lapply(d, function(x) { s <- dm_load(x); if (is.null(s)) return(NULL)
    r <- s$records %||% data.table()
    pend <- if (nrow(r)) sum(r$status == "pending") else 0L
    data.table(id = basename(x), file = s$meta$file %||% "", reference = substr(s$meta$reference %||% s$study$reference %||% "", 1, 90),
               in_database = if (isTRUE(s$meta$in_db)) "yes" else if (identical(s$meta$in_db, FALSE)) "no" else "",
               status = if (!nrow(r)) "to extract" else if (pend) "to validate" else if (isTRUE(s$meta$added_to_db)) "added" else "validated",
               records = nrow(r), pending = pend, accepted = if (nrow(r)) sum(r$status == "accepted") else 0L,
               errors = if (nrow(r) && "severity" %in% names(r)) sum(r$severity == "error") else 0L,
               updated = format(file.mtime(file.path(x, "state.rds")), "%Y-%m-%d %H:%M")) }), fill = TRUE)
  ## folders without a source (search/, database/ ...) give no row: an empty library has no columns to sort
  if (!nrow(out)) return(data.table(id = character(0), file = character(0), reference = character(0), in_database = character(0), status = character(0),
                                    records = integer(0), pending = integer(0), accepted = integer(0), errors = integer(0), updated = character(0)))
  out[order(updated, decreasing = TRUE)]
}

## =================================================================
## Finding new sources
## =================================================================
## Trustworthy bibliographic indexes, searched through their APIs:
##   OpenAlex  free, no key (an e-mail makes it faster); journals, books,
##             theses and reports with their open-access PDF when there is
##             one; retracted works are left out
##   Crossref  free, no key; DOIs registered by the publishers
##   Scopus    Elsevier's curated index; needs an API key (dev.elsevier.com)
##             and an institutional subscription (the campus network or an
##             institutional token)
##   Semantic Scholar  free (a key raises the rate limit)
## Google Scholar has no API and does not allow automated searching: the
## app opens the same search in Google Scholar, and imports DOIs or the
## CSV exported from Scopus, Web of Science or Publish or Perish.
## Every result is scored on its title and abstract (diet terms, region,
## predator) and flagged for trust: peer-reviewed journal, in DOAJ,
## retracted, cited by.

## search terms in several languages (titles and abstracts of older and
## grey literature are often not in English)
DM_DIET_TERMS <- c("diet", "feeding", "stomach content", "stomach contents", "trophic ecology", "food habits", "prey", "stable isotope",
                   "metabarcoding", "dieta", "alimentaci\u00f3n", "contenido estomacal", "alimentazione", "contenuto stomacale",
                   "r\u00e9gime alimentaire", "contenus stomacaux", "alimentaci\u00f3", "contingut estomacal")
DM_REGION_TERMS <- c("Mediterranean", "Mediterr\u00e1neo", "Mediterraneo", "M\u00e9diterran\u00e9e", "Alboran", "Balearic", "Baleares", "Catalan",
                     "Gulf of Lion", "Ligurian", "Tyrrhenian", "Sardinia", "Corsica", "Algeria", "Tunisia", "Sicily")   # search words
DM_REGION_STEMS <- c("Mediterranean", "Mediterr\u00e1neo", "Mediterraneo", "M\u00e9diterran\u00e9e", "Mediterrani", "Alboran", "Balear", "Catal",
                     "Gulf of Lion", "Golfe du Lion", "Golfo de Le\u00f3n", "Ligur", "Tyrrhen", "Tirren", "Sardini", "Sardegna", "Cors",
                     "Algeria", "Alg\u00e9rie", "Tunisia", "Tunisie", "Sicil", "Ebro", "Valencia", "Murcia", "Provence", "Marseille", "Napoli", "Naples")

.dm_get <- function(url, query = list(), headers = list(), timeout = 60) {
  req <- httr2::request(url) |> httr2::req_url_query(!!!query) |> httr2::req_user_agent("DietMiner (EwE tool suite)") |>
    httr2::req_timeout(timeout) |> httr2::req_error(is_error = function(r) FALSE) |>
    httr2::req_retry(max_tries = 3, is_transient = function(r) httr2::resp_status(r) %in% c(429, 500, 502, 503))
  if (length(headers)) req <- do.call(httr2::req_headers, c(list(req), headers))
  r <- httr2::req_perform(req)
  if (httr2::resp_status(r) >= 400) stop(sprintf("%s answered %d", httr2::url_parse(url)$hostname, httr2::resp_status(r)))
  httr2::resp_body_json(r, simplifyVector = FALSE)
}
.dm_q <- function(x) ifelse(grepl(" ", x), paste0('"', x, '"'), x)
## Boolean query: (diet terms) AND (region terms) [AND (predator terms)]
dm_query <- function(predators = character(0), diet = DM_DIET_TERMS, region = DM_REGION_TERMS) {
  g <- function(v) if (length(v)) paste0("(", paste(.dm_q(v), collapse = " OR "), ")") else NULL
  paste(c(g(diet), g(region), g(predators)), collapse = " AND ")
}
.dm_s <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(unlist(x)[1])
.dm_abstract_oa <- function(inv) {
  if (is.null(inv) || !length(inv)) return(NA_character_)
  pos <- unlist(lapply(names(inv), function(w) setNames(unlist(inv[[w]]), rep(w, length(inv[[w]])))))
  paste(names(sort(pos)), collapse = " ")
}
.dm_doi <- function(x) { x <- tolower(trimws(as.character(x))); x <- sub("^https?://(dx\\.)?doi\\.org/", "", x); x[!nzchar(x)] <- NA; x }

dm_search_openalex <- function(query, years = c(1900, as.integer(format(Sys.Date(), "%Y"))), n = 200, email = "") {
  out <- list(); cursor <- "*"
  filt <- sprintf("from_publication_date:%d-01-01,to_publication_date:%d-12-31,is_retracted:false", years[1], years[2])
  while (length(out) < n && !is.null(cursor)) {
    q <- list(search = query, filter = filt, `per-page` = min(200, n), cursor = cursor,
              select = "id,doi,title,publication_year,type,language,cited_by_count,primary_location,best_oa_location,open_access,authorships,abstract_inverted_index,is_retracted")
    if (nzchar(email)) q$mailto <- email
    j <- .dm_get("https://api.openalex.org/works", q)
    if (!length(j$results)) break
    out <- c(out, j$results); cursor <- j$meta$next_cursor
  }
  rbindlist(lapply(out[seq_len(min(n, length(out)))], function(w) {
    src <- w$primary_location$source
    au <- vapply(w$authorships %||% list(), function(a) .dm_s(a$author$display_name), "")
    data.table(doi = .dm_doi(.dm_s(w$doi)), title = .dm_s(w$title), year = as.integer(.dm_s(w$publication_year)),
               authors = paste(head(au, 3), collapse = "; "), n_authors = length(au),
               journal = .dm_s(src$display_name), source_type = .dm_s(src$type), work_type = .dm_s(w$type), language = .dm_s(w$language),
               in_doaj = isTRUE(src$is_in_doaj), retracted = isTRUE(w$is_retracted), cited_by = as.integer(.dm_s(w$cited_by_count)),
               open_access = isTRUE(w$open_access$is_oa), pdf_url = .dm_s(w$best_oa_location$pdf_url),
               landing_url = .dm_s(w$best_oa_location$landing_page_url %||% w$primary_location$landing_page_url),
               abstract = .dm_abstract_oa(w$abstract_inverted_index), found_in = "OpenAlex")
  }), fill = TRUE)
}
dm_search_crossref <- function(query_words, years = c(1900, as.integer(format(Sys.Date(), "%Y"))), n = 200, email = "") {
  q <- list(query.bibliographic = query_words, rows = min(n, 1000),
            filter = sprintf("from-pub-date:%d,until-pub-date:%d,type:journal-article", years[1], years[2]),
            select = "DOI,title,container-title,issued,author,is-referenced-by-count,abstract,link,type")
  if (nzchar(email)) q$mailto <- email
  j <- .dm_get("https://api.crossref.org/works", q)
  rbindlist(lapply(j$message$items %||% list(), function(w) {
    au <- vapply(w$author %||% list(), function(a) paste(a$family %||% "", a$given %||% ""), "")
    pdf <- Filter(function(l) identical(l$`content-type`, "application/pdf"), w$link %||% list())
    data.table(doi = .dm_doi(.dm_s(w$DOI)), title = .dm_s(w$title), year = as.integer(.dm_s(w$issued$`date-parts`[[1]][[1]])),
               authors = paste(head(au, 3), collapse = "; "), n_authors = length(au), journal = .dm_s(w$`container-title`),
               source_type = "journal", work_type = .dm_s(w$type), language = .dm_s(w$language), in_doaj = NA, retracted = FALSE,
               cited_by = as.integer(.dm_s(w$`is-referenced-by-count`)), open_access = NA,
               pdf_url = if (length(pdf)) .dm_s(pdf[[1]]$URL) else NA_character_, landing_url = paste0("https://doi.org/", .dm_s(w$DOI)),
               abstract = gsub("<[^>]+>", "", .dm_s(w$abstract)), found_in = "Crossref")
  }), fill = TRUE)
}
## Scopus: TITLE-ABS-KEY query; key from the app or SCOPUS_API_KEY / ELSEVIER_API_KEY;
## inst_token only if the institution gave one
dm_search_scopus <- function(diet, region, predators = character(0), years = c(1900, as.integer(format(Sys.Date(), "%Y"))), n = 200,
                             key = Sys.getenv("SCOPUS_API_KEY", Sys.getenv("ELSEVIER_API_KEY")), inst_token = Sys.getenv("SCOPUS_INSTTOKEN")) {
  if (!nzchar(key)) stop("Scopus needs an API key (dev.elsevier.com) and access through your institution.")
  g <- function(v) if (length(v)) paste0("TITLE-ABS-KEY(", paste(.dm_q(v), collapse = " OR "), ")") else NULL
  q <- paste(c(g(diet), g(region), g(predators), sprintf("PUBYEAR > %d AND PUBYEAR < %d", years[1] - 1, years[2] + 1)), collapse = " AND ")
  h <- list(`X-ELS-APIKey` = key, Accept = "application/json"); if (nzchar(inst_token)) h$`X-ELS-Insttoken` <- inst_token
  out <- list(); start <- 0
  while (length(out) < n) {
    j <- .dm_get("https://api.elsevier.com/content/search/scopus", list(query = q, count = 25, start = start), h)
    e <- j$`search-results`$entry %||% list(); if (!length(e) || !is.null(e[[1]]$error)) break
    out <- c(out, e); start <- start + length(e)
    if (start >= as.integer(j$`search-results`$`opensearch:totalResults` %||% 0)) break
  }
  rbindlist(lapply(out[seq_len(min(n, length(out)))], function(w) data.table(
    doi = .dm_doi(.dm_s(w$`prism:doi`)), title = .dm_s(w$`dc:title`), year = as.integer(substr(.dm_s(w$`prism:coverDate`), 1, 4)),
    authors = .dm_s(w$`dc:creator`), n_authors = NA_integer_, journal = .dm_s(w$`prism:publicationName`), source_type = "journal",
    work_type = .dm_s(w$subtypeDescription), language = NA_character_, in_doaj = NA, retracted = FALSE,
    cited_by = as.integer(.dm_s(w$`citedby-count`)), open_access = identical(.dm_s(w$openaccess), "1"), pdf_url = NA_character_,
    landing_url = if (!is.na(.dm_s(w$`prism:doi`))) paste0("https://doi.org/", .dm_s(w$`prism:doi`)) else NA_character_,
    abstract = NA_character_, found_in = "Scopus")), fill = TRUE)
}
dm_search_semantic <- function(query_words, years = c(1900, as.integer(format(Sys.Date(), "%Y"))), n = 100, key = Sys.getenv("S2_API_KEY")) {
  j <- .dm_get("https://api.semanticscholar.org/graph/v1/paper/search",
               list(query = query_words, year = paste0(years[1], "-", years[2]), limit = min(n, 100),
                    fields = "title,year,venue,externalIds,openAccessPdf,citationCount,abstract,publicationTypes,authors"),
               if (nzchar(key)) list(`x-api-key` = key) else list())
  rbindlist(lapply(j$data %||% list(), function(w) data.table(
    doi = .dm_doi(.dm_s(w$externalIds$DOI)), title = .dm_s(w$title), year = as.integer(.dm_s(w$year)),
    authors = paste(head(vapply(w$authors %||% list(), function(a) .dm_s(a$name), ""), 3), collapse = "; "), n_authors = length(w$authors %||% list()),
    journal = .dm_s(w$venue), source_type = if ("JournalArticle" %in% unlist(w$publicationTypes)) "journal" else NA_character_,
    work_type = paste(unlist(w$publicationTypes), collapse = ";"), language = NA_character_, in_doaj = NA, retracted = FALSE,
    cited_by = as.integer(.dm_s(w$citationCount)), open_access = !is.null(w$openAccessPdf), pdf_url = .dm_s(w$openAccessPdf$url),
    landing_url = if (!is.na(.dm_s(w$externalIds$DOI))) paste0("https://doi.org/", .dm_s(w$externalIds$DOI)) else NA_character_,
    abstract = .dm_s(w$abstract), found_in = "Semantic Scholar")), fill = TRUE)
}
## Records of given DOIs (from a Scopus / Web of Science / Scholar export or typed)
dm_lookup_dois <- function(dois, email = "") {
  dois <- unique(na.omit(.dm_doi(dois))); if (!length(dois)) return(data.table())
  rbindlist(lapply(split(dois, ceiling(seq_along(dois) / 50)), function(d)
    tryCatch({ q <- paste0("doi:", paste(d, collapse = "|"))
      r <- dm_search_openalex_filter(q, email); r[, found_in := "imported"] }, error = function(e) data.table())), fill = TRUE)
}
dm_search_openalex_filter <- function(filter, email = "") {
  q <- list(filter = filter, `per-page` = 50,
            select = "id,doi,title,publication_year,type,language,cited_by_count,primary_location,best_oa_location,open_access,authorships,abstract_inverted_index,is_retracted")
  if (nzchar(email)) q$mailto <- email
  j <- .dm_get("https://api.openalex.org/works", q)
  f <- function(w) { src <- w$primary_location$source; au <- vapply(w$authorships %||% list(), function(a) .dm_s(a$author$display_name), "")
    data.table(doi = .dm_doi(.dm_s(w$doi)), title = .dm_s(w$title), year = as.integer(.dm_s(w$publication_year)), authors = paste(head(au, 3), collapse = "; "),
               n_authors = length(au), journal = .dm_s(src$display_name), source_type = .dm_s(src$type), work_type = .dm_s(w$type), language = .dm_s(w$language),
               in_doaj = isTRUE(src$is_in_doaj), retracted = isTRUE(w$is_retracted), cited_by = as.integer(.dm_s(w$cited_by_count)),
               open_access = isTRUE(w$open_access$is_oa), pdf_url = .dm_s(w$best_oa_location$pdf_url),
               landing_url = .dm_s(w$best_oa_location$landing_page_url %||% w$primary_location$landing_page_url),
               abstract = .dm_abstract_oa(w$abstract_inverted_index), found_in = "OpenAlex") }
  rbindlist(lapply(j$results %||% list(), f), fill = TRUE)
}
## DOIs from an export: any column named like DOI (CSV, ; or , separated)
dm_dois_from_file <- function(path) {
  d <- tryCatch(fread(path, sep = "auto", encoding = "UTF-8", fill = TRUE), error = function(e) data.table())
  k <- grep("^doi$|\\bdoi\\b", names(d), ignore.case = TRUE)[1]
  if (!is.na(k)) return(.dm_doi(d[[k]]))
  regmatches(readLines(path, warn = FALSE), gregexpr("10\\.[0-9]{4,9}/[^[:space:]\";,]+", readLines(path, warn = FALSE))) |> unlist() |> .dm_doi()
}
## Merge the indexes (same DOI, else same title), score and flag
.dm_ntitle <- function(x) gsub("[^a-z0-9]", "", tolower(x))
dm_merge_results <- function(res, predators = character(0), known_dois = character(0), known_titles = character(0)) {
  x <- rbindlist(res, fill = TRUE); if (!nrow(x)) return(x)
  x[, key := ifelse(!is.na(doi), doi, .dm_ntitle(title))]
  x <- x[, .(doi = doi[!is.na(doi)][1] %||% NA_character_, title = title[which.max(nchar(title))], year = year[!is.na(year)][1] %||% NA_integer_,
             authors = authors[nzchar(authors)][1] %||% NA_character_, journal = journal[!is.na(journal)][1] %||% NA_character_,
             source_type = source_type[!is.na(source_type)][1] %||% NA_character_, work_type = work_type[!is.na(work_type)][1] %||% NA_character_,
             language = language[!is.na(language)][1] %||% NA_character_, in_doaj = any(in_doaj %in% TRUE), retracted = any(retracted %in% TRUE),
             cited_by = as.numeric(suppressWarnings(max(cited_by, na.rm = TRUE))), open_access = any(open_access %in% TRUE),
             pdf_url = pdf_url[!is.na(pdf_url)][1] %||% NA_character_, landing_url = landing_url[!is.na(landing_url)][1] %||% NA_character_,
             abstract = abstract[which.max(nchar(ifelse(is.na(abstract), "", abstract)))], found_in = paste(sort(unique(found_in)), collapse = "; ")), by = key]
  x[!is.finite(cited_by), cited_by := NA_real_]
  x <- x[!retracted %in% TRUE]
  txt <- enc2utf8(tolower(paste(x$title, x$abstract)))
  hit <- function(terms) vapply(txt, function(t) sum(vapply(enc2utf8(tolower(terms)), function(w) grepl(w, t, fixed = TRUE, useBytes = TRUE), TRUE)), 0L, USE.NAMES = FALSE)
  x[, `:=`(diet_terms = hit(DM_DIET_TERMS), region_terms = hit(DM_REGION_STEMS), predator_terms = if (length(predators)) hit(predators) else NA_integer_)]
  x[, score := pmin(diet_terms, 3) * 2 + pmin(region_terms, 2) + ifelse(is.na(predator_terms), 0, pmin(predator_terms, 2) * 2) + (!is.na(abstract)) * 0.5]
  x[, trust := fifelse(source_type %in% "journal" | work_type %in% c("article", "review", "journal-article"), "peer-reviewed journal",
               fifelse(work_type %in% c("dissertation", "report", "book", "book-chapter"), work_type, "other (check)"))]
  x[, in_library := (!is.na(doi) & doi %in% .dm_doi(known_dois)) | .dm_ntitle(title) %in% .dm_ntitle(known_titles)]
  setorder(x, -score, -year)
  x[, key := NULL][]
}
## AI screening of search results: title and abstract of each record go to
## Claude with a screening context (DietMiner/context/screening_context_*.md);
## the answer comes back through a tool schema, one decision per record
dm_screen_ai <- function(x, context, key = Sys.getenv("ANTHROPIC_API_KEY"), model = "claude-haiku-5-5", batch = 25, progress = NULL) {
  if (!nzchar(key)) stop("No Claude API key: set ANTHROPIC_API_KEY.")
  ctx <- dm_context_read(context)
  schema <- list(type = "object", required = list("decisions"), properties = list(decisions = list(type = "array", items = list(type = "object",
    required = list("id", "decision", "reason"), properties = list(id = list(type = "integer"), decision = list(type = "string", enum = list("include", "maybe", "exclude")),
      reason = list(type = "string"), predator = list(type = "string"), area = list(type = "string"), method = list(type = "string"))))))
  ids <- seq_len(nrow(x)); out <- list()
  for (b in split(ids, ceiling(ids / batch))) {
    recs <- paste(sprintf("[%d] %s (%s, %s)\n%s", b, x$title[b], x$year[b], x$journal[b] %||% "", ifelse(is.na(x$abstract[b]), "(no abstract)", substr(x$abstract[b], 1, 2500))), collapse = "\n\n")
    body <- list(model = model, max_tokens = 8000, temperature = 0,
                 tools = list(list(name = "screen_records", description = "Record one screening decision per record.", input_schema = schema)),
                 tool_choice = list(type = "tool", name = "screen_records"),
                 messages = list(list(role = "user", content = paste0(ctx$text, "\n\nRECORDS\n\n", recs))))
    r <- httr2::request("https://api.anthropic.com/v1/messages") |>
      httr2::req_headers(`x-api-key` = key, `anthropic-version` = "2023-06-01", `content-type` = "application/json") |>
      httr2::req_body_json(body, auto_unbox = TRUE) |> httr2::req_timeout(600) |> httr2::req_error(is_error = function(r) FALSE) |>
      httr2::req_retry(max_tries = 3, is_transient = function(r) httr2::resp_status(r) %in% c(429, 500, 502, 503, 529)) |> httr2::req_perform()
    j <- httr2::resp_body_json(r, simplifyVector = FALSE)
    if (httr2::resp_status(r) >= 400) stop("Claude API ", httr2::resp_status(r), ": ", j$error$message %||% "error")
    tu <- Filter(function(k) identical(k$type, "tool_use"), j$content)
    if (length(tu)) out[[length(out) + 1]] <- rbindlist(lapply(tu[[1]]$input$decisions, function(d) as.data.table(lapply(d, function(v) v %||% NA))), fill = TRUE)
    if (is.function(progress)) progress(max(b) / nrow(x))
  }
  d <- rbindlist(out, fill = TRUE); if (!nrow(d)) d <- data.table(id = integer(0))
  for (k in c("decision", "reason", "predator", "area", "method")) if (!k %in% names(d)) d[, (k) := NA_character_]
  d <- unique(d, by = "id")
  y <- copy(x)[, id := .I][d, on = "id", `:=`(ai_decision = i.decision, ai_reason = i.reason, ai_predator = i.predator, ai_area = i.area, ai_method = i.method)]
  y[, `:=`(id = NULL, ai_context = ctx$id, ai_model = model)][]
}
## Titles of the references already in the database (template Reference_list)
dm_known_references <- function(template_path) {
  if (dir.exists(template_path) || grepl("\\.(accdb|mdb)$", template_path, ignore.case = TRUE))
    return(tryCatch({ d <- dm_db_table(template_path, "Diets_data"); if (is.null(d)) character(0) else unique(na.omit(d$Reference)) }, error = function(e) character(0)))
  sh <- tryCatch(readxl::excel_sheets(template_path), error = function(e) character(0))
  if (!"Reference_list" %in% sh) return(character(0))
  r <- readxl::read_excel(template_path, "Reference_list", col_types = "text")
  k <- grep("References", names(r))[1]; if (is.na(k)) character(0) else na.omit(r[[k]])
}
## Download an open-access PDF into a new library folder
dm_download_pdf <- function(url, lib, meta) {
  id <- dm_source_id(paste0(substr(gsub("[^A-Za-z0-9]+", "_", meta$title %||% "source"), 1, 40), ".pdf")); d <- file.path(lib, id)
  dir.create(d, showWarnings = FALSE); f <- file.path(d, "source.pdf")
  r <- httr2::request(url) |> httr2::req_user_agent("DietMiner (EwE tool suite)") |> httr2::req_timeout(120) |>
    httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform(path = f)
  ok <- httr2::resp_status(r) < 400 && file.exists(f) && identical(readBin(f, "raw", 4), charToRaw("%PDF"))
  if (!ok) { unlink(d, recursive = TRUE); stop("not a PDF at ", url, " (the publisher may need a login: open the link and download it)") }
  dm_save(d, list(meta = meta, study = list(), records = data.table(), log = data.table())); id
}

## =================================================================
## Comparison with an answer key (curated records of the same source)
## =================================================================
## mine, key: tables in the DATA_ENTRY columns (DietMiner's export and the
## answer key, e.g. example/example_answer_key.xlsx). Records are paired on predator and prey
## code (exact), then on predator code and prey genus (the first part of
## the code: Merl_mer -> Merl), and within a pair by the closest value.
## The value compared is the key's metric (WEIGHT, VOLUME, FREQUENCY or
## both_prey, the first given); isotope studies (Method 1) keep their
## proportions as % in the key, compared with DietMiner's SIA x 100.
.dm_val <- function(x, cols) { for (k in cols) if (k %in% names(x)) { v <- suppressWarnings(as.numeric(x[[k]])); if (!is.na(v)) return(list(v = v, m = k)) }; list(v = NA_real_, m = NA_character_) }
dm_benchmark <- function(mine, key) {
  mine <- as.data.table(mine); key <- as.data.table(key)
  bp <- function(d) names(d)[trimws(names(d)) == "both_prey"][1]
  kcols <- c("WEIGHT", "VOLUME", "FREQUENCY", bp(key))
  key[, kid := .I]; mine[, mid := .I]
  kv <- lapply(seq_len(nrow(key)), function(i) .dm_val(key[i], kcols))
  key[, `:=`(k_value = vapply(kv, `[[`, 1, "v"), k_metric = vapply(kv, function(z) z$m %||% NA_character_, ""))]
  key[, k_metric := sub("^ ", "", k_metric)]
  mval <- function(i, metric, method) {
    r <- mine[i]
    if (!is.na(metric) && metric %in% names(r)) { v <- suppressWarnings(as.numeric(r[[metric]])); if (!is.na(v)) return(v) }
    if (identical(as.character(method), "1")) { s <- suppressWarnings(as.numeric(r$Mean_SIA_MixedModels)); if (!is.na(s)) return(if (s <= 1) s * 100 else s) }
    NA_real_                                   # only the same measure is compared (%W with %W, not %N with %W)
  }
  mmetric <- function(i) .dm_val(mine[i], c("WEIGHT", "VOLUME", "FREQUENCY", "NUMBER", "IRI"))$m
  gen <- function(code) sub("_.*$", "", code)
  key[, `:=`(m_id = NA_integer_, match = "missed", m_value = NA_real_)]
  used <- integer(0)
  for (level in c("code", "genus")) {
    for (i in which(key$match == "missed")) {
      cand <- setdiff(if (level == "code") mine[Code_predator == key$Code_predator[i] & Code_prey == key$Code_prey[i], mid]
                      else mine[Code_predator == key$Code_predator[i] & gen(Code_prey) == gen(key$Code_prey[i]), mid], used)
      if (!length(cand)) next
      vals <- vapply(cand, function(j) mval(j, key$k_metric[i], key$Method[i]), 0)
      j <- cand[which.min(ifelse(is.na(vals) | is.na(key$k_value[i]), Inf, abs(vals - key$k_value[i])))]
      if (!length(j)) j <- cand[1]
      used <- c(used, j)
      set(key, i, c("m_id", "match", "m_value"), list(j, if (level == "code") "found" else "found (prey genus)", mval(j, key$k_metric[i], key$Method[i])))
    }
  }
  key[, diff := m_value - k_value]
  key[match != "missed" & is.na(m_value) & !is.na(k_value), match := paste0(match, ", other measure (", vapply(m_id, function(j) mmetric(j) %||% "none", ""), ")")]
  extra <- mine[!mid %in% used]
  pred_missing <- setdiff(unique(key$Code_predator), unique(mine$Code_predator))
  d <- key[!is.na(diff)]
  summary <- data.table(
    measure = c("Records in the answer key", "  found (same codes)", "  found (prey genus only)", "  missed", "  found, but another measure read",
                "Records read by DietMiner", "  in the answer key", "  not in the key (extra)",
                "Values compared", "  median difference (points)", "  within 1 point", "  within 5 points",
                "Predators of the key not read"),
    value = c(nrow(key), sum(startsWith(key$match, "found") & !grepl("prey genus", key$match)), sum(grepl("prey genus", key$match)),
              sum(key$match == "missed"), sum(grepl("other measure", key$match)),
              nrow(mine), length(used), nrow(extra),
              nrow(d), if (nrow(d)) round(stats::median(abs(d$diff)), 2) else NA, if (nrow(d)) sprintf("%.0f%%", 100 * mean(abs(d$diff) <= 1)) else NA,
              if (nrow(d)) sprintf("%.0f%%", 100 * mean(abs(d$diff) <= 5)) else NA, if (length(pred_missing)) paste(pred_missing, collapse = ", ") else "none"))
  summary[, value := as.character(value)]
  ev <- vapply(seq_len(nrow(extra)), function(i) .dm_val(extra[i], c("WEIGHT", "VOLUME", "FREQUENCY", "NUMBER", "IRI", "Mean_SIA_MixedModels"))$v, 0)
  detail <- rbind(
    key[, .(match, Code_predator, Code_prey, metric = k_metric, key_value = k_value, dietminer_value = m_value, diff = round(diff, 2),
            dietminer_prey = if (!all(is.na(m_id))) mine$Code_prey[m_id] else NA_character_)],
    if (nrow(extra)) extra[, .(match = "extra (not in key)", Code_predator, Code_prey, metric = NA_character_, key_value = NA_real_,
              dietminer_value = ev, diff = NA_real_, dietminer_prey = Code_prey)], fill = TRUE)
  list(summary = summary, detail = detail)
}


## =================================================================
## Comparing extraction contexts on an answer key
## =================================================================
## Each context file is used to read the same source (pages, engine, model);
## the records are coded with the reference tables loaded (ref) and compared
## with the answer key (dm_benchmark). Extractions are kept in cache_dir by
## the context's text, the PDF, the pages and the model, so a context is
## paid for once. One row per context: recall = key records found (same
## codes or prey genus) / key records; precision = records read that are in
## the key / records read; values within 5 points; tokens used.
dm_context_eval <- function(pdf, key, contexts, ref = NULL, engine = "claude", model = NULL, api_key = Sys.getenv("ANTHROPIC_API_KEY"),
                            url = "http://localhost:11434", pages = NULL, chunk = 8, cache_dir = tempdir(), progress = NULL) {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  pdf_id <- substr(unname(tools::md5sum(pdf)), 1, 10)
  rows <- lapply(seq_along(contexts), function(i) {
    ctx <- dm_context_read(contexts[i])
    cf <- file.path(cache_dir, paste0(gsub("[^A-Za-z0-9@_-]", "_", ctx$id), "_", pdf_id, "_", gsub("[^A-Za-z0-9._-]", "_", model %||% engine),
                                      "_", paste(range(pages %||% 0), collapse = "-"), ".rds"))
    if (is.function(progress)) progress(i / length(contexts), ctx$id)
    res <- if (file.exists(cf)) readRDS(cf) else { r <- dm_extract(pdf, engine, pages, chunk, model, api_key, url, context = ctx); saveRDS(r, cf); r }
    rec <- res$records
    if (!nrow(rec)) return(data.table(context = ctx$id, records_read = 0L, note = paste(unique(res$log$error), collapse = "; ")))
    rec <- if (!is.null(ref)) dm_codes(rec, ref) else { for (k in c("prey_code", "predator_code")) if (!k %in% names(rec)) set(rec, j = k, value = NA_character_); rec }
    if ("is_subtotal" %in% names(rec)) rec <- rec[!is_subtotal %in% TRUE]
    b <- dm_benchmark(dm_data_entry(rec, res$study), key)$summary
    v <- function(m) b$value[trimws(b$measure) == m]
    nk <- as.numeric(v("Records in the answer key")); nr <- as.numeric(v("Records read by DietMiner"))
    data.table(context = ctx$id, records_read = nr, key_records = nk,
               found = as.numeric(v("found (same codes)")), found_genus = as.numeric(v("found (prey genus only)")), missed = as.numeric(v("missed")),
               extra = as.numeric(v("not in the key (extra)")),
               recall = (as.numeric(v("found (same codes)")) + as.numeric(v("found (prey genus only)"))) / nk,
               precision = if (nr > 0) as.numeric(v("in the answer key")) / nr else NA_real_,
               values_within_5 = v("within 5 points"), median_diff = v("median difference (points)"),
               in_tokens = sum(res$log$in_tokens, na.rm = TRUE), out_tokens = sum(res$log$out_tokens, na.rm = TRUE), note = "")
  })
  rbindlist(rows, fill = TRUE)
}
