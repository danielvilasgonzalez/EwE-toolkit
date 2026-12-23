## EwE tool suite - DietMiner. This file: DietMiner/screen_literature.R
## =================================================================
## Literature screening: new diet papers since the last run
## Created by: Daniel Vilas
##
## Searches OpenAlex and Crossref with the saved searches, keeps the papers
## that are neither in the diet database nor reported in an earlier run, and
## (with a Claude API key) sorts them into include / maybe / exclude with
## the screening context in DietMiner/context/screening/. Run it once a month:
## by hand, or with your computer's scheduler (see DietMiner/README.md).
##
## Run from the repository folder:   Rscript DietMiner/screen_literature.R
##
## Reads   <out_dir>/dietminer/screening/searches.csv   (made on the first run;
##           edit it: one search per row, predators separated by |)
##         <out_dir>/dietminer/settings.json            (template path, e-mail; set in the app)
## Writes  <out_dir>/dietminer/screening/<date>_new_papers.csv   (; separated)
##         <out_dir>/dietminer/screening/<date>_new_papers.md    (to read)
##         <out_dir>/dietminer/screening/seen.csv                 (DOIs and titles already reported)
## =================================================================

## --- settings you may change -------------------------------------------------
MONTHS_BACK_FIRST_RUN <- 12          # how far back the first run looks
AI_SCREENING          <- TRUE        # sort with Claude when ANTHROPIC_API_KEY is set
AI_MODEL              <- "claude-haiku-5-5"
SCREEN_CONTEXT        <- "screening_context_v1.md"   # in DietMiner/context/screening/ or <out_dir>/dietminer/contexts/
MAX_PER_SEARCH        <- 200
## -----------------------------------------------------------------------------

suppressPackageStartupMessages(library(data.table))
.find_repo <- function(d = getwd()) { for (i in 1:5) { if (file.exists(file.path(d, "WMed-EwEbuilder", "wmed_paths.R"))) return(d); d <- dirname(d) }; NA_character_ }
.self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])     # works when a scheduler starts it from another folder
repo <- .find_repo(); if (is.na(repo) && !is.na(.self)) repo <- .find_repo(dirname(normalizePath(.self)))
if (is.na(repo)) stop("Run this from the EwE-toolkit folder (or a folder inside it).")
source(file.path(repo, "DietMiner", "lib_dietminer.R"))
out_dir <- tryCatch({ source(file.path(repo, "WMed-EwEbuilder", "wmed_paths.R")); wmed_set_paths(git_dir = repo, quiet = TRUE); get("out_dir", envir = .GlobalEnv) },
                    error = function(e) NA_character_)
lib <- if (is.na(out_dir)) path.expand("~/DietMiner") else file.path(out_dir, "dietminer")
scr <- file.path(lib, "screening"); dir.create(scr, recursive = TRUE, showWarnings = FALSE)
today <- Sys.Date(); log <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")

## saved searches (made with a default on the first run)
f_s <- file.path(scr, "searches.csv")
if (!file.exists(f_s)) fwrite(data.table(name = c("all predators", "small pelagics", "demersal fish", "cephalopods and decapods", "top predators"),
                                         predators = c("", "Sardina pilchardus|Engraulis encrasicolus|Trachurus|Scomber|Sardinella",
                                                       "Merluccius merluccius|Mullus|Pagellus|Lophius|Scyliorhinus|Raja",
                                                       "Octopus|Sepia|Loligo|Illex|Todarodes|Nephrops|Parapenaeus|Aristeus",
                                                       "Balaenoptera physalus|Tursiops|Stenella|Caretta caretta|Thunnus thynnus|Xiphias|Puffinus|Calonectris")),
                              f_s, sep = ";")
searches <- fread(f_s, sep = ";", colClasses = "character"); searches[is.na(predators), predators := ""]
settings <- if (file.exists(file.path(lib, "settings.json"))) jsonlite::read_json(file.path(lib, "settings.json")) else list()
email <- settings$email %||% ""

## period: from the last run (or MONTHS_BACK_FIRST_RUN) to today
f_last <- file.path(scr, "last_run.txt")
since <- if (file.exists(f_last)) as.Date(readLines(f_last, n = 1)) else seq(today, by = paste0("-", MONTHS_BACK_FIRST_RUN, " months"), length.out = 2)[2]
years <- c(as.integer(format(since, "%Y")), as.integer(format(today, "%Y")))
log("Searching papers published", years[1], "-", years[2], "(new since", format(since), ")")

res <- list()
for (i in seq_len(nrow(searches))) {
  p <- trimws(strsplit(searches$predators[i], "|", fixed = TRUE)[[1]]); p <- p[nzchar(p)]
  q <- dm_query(p)
  for (src in c("OpenAlex", "Crossref")) {
    r <- tryCatch(if (src == "OpenAlex") dm_search_openalex(q, years, MAX_PER_SEARCH, email)
                  else dm_search_crossref(paste(c(head(DM_DIET_TERMS, 3), "Mediterranean", p), collapse = " "), years, MAX_PER_SEARCH, email),
                  error = function(e) { log("  ", src, "failed for", searches$name[i], ":", conditionMessage(e)); data.table() })
    if (nrow(r)) { r[, search := searches$name[i]]; res[[length(res) + 1]] <- r }
    log("  ", searches$name[i], "/", src, ":", nrow(r), "records")
  }
}
if (!length(res)) stop("No search answered: check the internet connection.")
hits <- rbindlist(res, fill = TRUE)[, .(search = paste(sort(unique(search)), collapse = "; ")), by = .(k = ifelse(is.na(doi), .dm_ntitle(title), doi))]

## known references: the database (titles of its references) and earlier runs
known_titles <- if (nzchar(settings$template %||% "") && file.exists(settings$template)) dm_known_references(settings$template) else character(0)
f_seen <- file.path(scr, "seen.csv")
seen <- if (file.exists(f_seen)) fread(f_seen, sep = ";", colClasses = "character") else setnames(data.table(character(0), character(0)), c("key", "first_seen"))
x <- dm_merge_results(res, known_titles = vapply(known_titles, dm_ref_title, ""))
x[, key := ifelse(!is.na(doi), doi, .dm_ntitle(title))]
x <- x[hits, on = .(key = k), search := i.search]
n_db <- sum(x$in_library); x <- x[!in_library %in% TRUE & !key %in% seen$key]
x <- x[diet_terms > 0 & region_terms > 0]                          # must name diet and the Mediterranean
x[, title := trimws(gsub("\\s+", " ", gsub("&amp;", "&", gsub("<[^>]+>", "", title), fixed = TRUE)))]
x <- x[!grepl("^(corrigendum|erratum|correction)", tolower(title))]
txt <- tolower(paste(x$title, x$abstract))
marine <- grepl("\\b(sea|marine|fish|fishes|stomach|prey|predator|coast|coastal|cetacean|dolphin|whale|seabird|turtle|shark|squid|octopus|cephalopod|crustacean|shelf|trawl)", txt)
human  <- grepl("mediterranean diet|patients|adherence|nutrition|obesity|cardiovascular|children|adults|elderly", txt) & !grepl("stomach content|prey", txt)
x <- x[marine & !human]                                               # leaves out human nutrition ("Mediterranean diet")
x <- x[is.na(year) | year >= years[1]]
log(nrow(x), "new papers (", n_db, "already in the database left out )")

## AI screening
if (AI_SCREENING && nzchar(Sys.getenv("ANTHROPIC_API_KEY")) && nrow(x)) {
  ctx <- c(file.path(repo, "DietMiner", "context", "screening", SCREEN_CONTEXT), file.path(lib, "contexts", SCREEN_CONTEXT))
  ctx <- ctx[file.exists(ctx)][1]; if (is.na(ctx)) stop("Screening context not found: ", SCREEN_CONTEXT)
  log("Screening", nrow(x), "papers with", AI_MODEL, "and", basename(ctx))
  x <- tryCatch(dm_screen_ai(x, ctx, model = AI_MODEL), error = function(e) { log("AI screening failed:", conditionMessage(e)); x })
} else if (nrow(x)) log("No AI screening (no ANTHROPIC_API_KEY, or AI_SCREENING is FALSE): papers ranked by score only")
if (!"ai_decision" %in% names(x)) x[, `:=`(ai_decision = NA_character_, ai_reason = NA_character_)]
x[, ord := match(ai_decision, c("include", "maybe", "exclude"))]; setorder(x, ord, -score, -year, na.last = TRUE); x[, ord := NULL]

## outputs
stem <- file.path(scr, paste0(format(today), "_new_papers"))
cols <- intersect(c("ai_decision", "ai_reason", "ai_predator", "ai_area", "ai_method", "title", "year", "authors", "journal", "doi", "landing_url",
                    "pdf_url", "open_access", "trust", "score", "search", "found_in", "abstract", "ai_context", "ai_model"), names(x))
fwrite(x[, ..cols], paste0(stem, ".csv"), sep = ";", dec = ",", bom = TRUE)
md <- c(paste0("# New diet papers, ", format(since), " to ", format(today)), "",
        sprintf("%d new papers from %d saved searches (OpenAlex, Crossref); %d already in the database left out.", nrow(x), nrow(searches), n_db),
        if ("ai_context" %in% names(x)) sprintf("Sorted by %s with %s; check every decision before relying on it.", AI_MODEL, x$ai_context[1]) else "Not sorted by AI: ranked by keyword score.", "")
for (d in c("include", "maybe", NA)) {
  y <- if (is.na(d)) x[is.na(ai_decision)] else x[ai_decision %in% d]; if (!nrow(y)) next
  md <- c(md, paste0("## ", if (is.na(d)) "Not sorted" else tools::toTitleCase(d), " (", nrow(y), ")"), "",
          sprintf("- %s (%s). *%s*. %s%s", y$title, y$year, y$journal %||% "", ifelse(is.na(y$doi), y$landing_url %||% "", paste0("https://doi.org/", y$doi)),
                  ifelse(is.na(y$ai_reason), "", paste0(" \u2014 ", y$ai_reason))), "")
}
if (any(x$ai_decision %in% "exclude")) md <- c(md, sprintf("%d excluded papers are listed in the CSV only.", sum(x$ai_decision %in% "exclude")))
writeLines(enc2utf8(md), paste0(stem, ".md"), useBytes = TRUE)
fwrite(rbind(seen, setnames(data.table(x$key, format(today)), c("key", "first_seen"))), f_seen, sep = ";")
writeLines(format(today), f_last)
log("Written:", basename(paste0(stem, ".csv")), "and", basename(paste0(stem, ".md")), "in", scr)
