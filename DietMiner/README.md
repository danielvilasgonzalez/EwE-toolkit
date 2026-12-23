# DietMiner

<img src="../WMed-EwEbuilder/images/dietminer_logo.png" alt="DietMiner" height="80">

Part of the [EwE-toolkit](../README.md). Start it from R with the repository folder as the working directory: `shiny::runApp("DietMiner")`, or with the DietMiner button of the WMed-EwEbuilder page.

Diet data (stomach contents, stable isotopes, metabarcoding) from PDFs into
the group's trophic database. Functions: `DietMiner/lib_dietminer.R`.

The flow, one tab per step:

- **1 Database**: give the diet database first (Access file, or its tables as CSV, or the metaweb template). DietMiner shows what it holds (records, references, predators, years) and the predators with fewest references; select some and search for new papers on them.
- **2 Find**: new sources from trustworthy bibliographic indexes: **OpenAlex**
  and **Crossref** (free, no key), **Semantic Scholar**, and **Scopus** (API
  key from dev.elsevier.com, and your institution's network or token; key
  from `SCOPUS_API_KEY` or typed, never saved). Predator names (any
  language) AND diet words AND region words, with years. **Google Scholar**
  has no API and does not allow automated searching: the app opens the same
  search there, and imports DOIs or the CSV exported from Google Scholar
  (Publish or Perish), Scopus or Web of Science. Retracted works are left
  out; each work shows whether it is a peer-reviewed journal paper, in DOAJ,
  how often it is cited, which indexes found it, whether it is already in the
  library or the database's Reference_list, and a score from its title and
  abstract. Screen (include / exclude, kept between sessions) and add the
  open-access PDFs to the library in one click; the others open at the
  publisher to download and add by hand.
- **Papers to get** (1 Find): included works with no open-access PDF. Each
  has *Open with CSIC access* (from a CSIC centre, or anywhere with the CSIC
  Lean Library extension and the person's own CSIC login); mark them *got it*,
  *requested* or *not available*; download the list for the ICM library
  (SURAD document delivery) or draft an e-mail asking the author for a copy.
  DietMiner never logs in to publishers or downloads paywalled papers itself.
- **Folder of PDFs** (2 Sources): save the PDFs you get in one folder and add
  all the new ones in one click; a PDF whose DOI matches a paper to get takes
  its reference and is marked *got it*.
- **3 Documents**: the template: the group's diet database (Access `.accdb`,
  read with mdbtools on macOS/Linux, `brew install mdbtools`, or the Access
  driver on Windows; or a folder with its tables as CSV: Species_data,
  Region, Diet_method, Collecting_data_codes, Diets_data), read on this
  computer only, which gives the species codes, common names, regions,
  method and life-stage codes, the Diets_data columns and the references
  already in it; or the metaweb template (`data_entry_metaweb.xlsx`). Add PDFs to the library (`out_dir/dietminer/`, one
  folder per source, kept between sessions); the reference and regions.
- **Already in the database?** Search results are matched to the references of the database (DOI, or the title inside a citation) and left out of screening. In 3 Documents, **Check selected against the database** reads the first pages of each PDF (DOI, title) and marks those already in it.
- **Batches**: select several documents in 3 Documents and click **Extract selected (batch)**; then go through them in 5 Validate with the Document menu or **Next document to validate**.
- **4 Extract**: the **Claude API** (best on tables, scans and old languages;
  the pages are sent to Anthropic; each person's own key, from
  `ANTHROPIC_API_KEY`, typed in the app, or saved with *Save my key on this
  computer* to `~/.Renviron` in their home folder; see *Keys for the group*) or a **local model with Ollama** (ollama.com; nothing
  leaves the computer; scanned pages need a vision model such as
  `qwen2.5vl`). Pages are read in chunks; every answer is kept as JSON.
  The model copies names as printed, gives English and scientific names,
  the values as printed, the page, the table and the row verbatim.
- **5 Validate**: names become the template's codes (scientific name, old
  name, genus, the name as printed or its English or common name,
  non-taxonomic group; species and genera not in the codes get a proposed
  code to check in WoRMS; families and higher taxa not in the codes are
  left for the curator). Checks: ranges, each diet's %W, %N, %IRI summing to ~100
  (subtotal rows left out), stomach numbers, years, places, the template's
  code lists, duplicates, figure and low-confidence readings, and that each
  value is printed on its page. The page is shown beside the selected
  record; accept, reject or edit; a **second reading** has the model check
  every record against its page.
- **6 Add to database**: accepted records in the template's columns, in order
  (Diets_data of the database, or DATA_ENTRY of the metaweb template), new
  taxonomic codes, the reference row, every field of each row (also %N, %IRI,
  page and evidence, which Diets_data has no column for) and the log (`.xlsx`,
  or `.csv` with `;` and decimal `,`); one source or all.

- **Add to the database**: the accepted records of every source go into
  Diets_data of the database given in 2 Sources (CSV folder or `.sqlite`
  copy), with new IDs after the last one; references already in it are left
  out, and a dated copy of Diets_data is kept in `backups/` first. For the
  Access file, download *Rows to add to Diets_data (.csv)* and append them in
  Access.

**Keys for the group (nobody shares a key)**:

1. The group has one Anthropic organization (console.anthropic.com), run by its
   administrator, who pays the bill and invites each member by e-mail.
2. Each member accepts, opens *API keys* in the console and creates a key of
   their own (e.g. "DietMiner - name").
3. In DietMiner > 3 Extract they paste it and click *Save my key on this
   computer*: it goes to `~/.Renviron` in their home folder only (not the
   project, the library or pCloud) and is used from then on. *Remove my key*
   takes it out.
4. Keys are never sent by e-mail or chat. When someone leaves, the
   administrator disables their key; nobody else is affected.
5. No key at all: *Local model (Ollama)* in 3 Extract (ollama.com and a vision
   model such as `ollama pull qwen2.5vl`). Nothing leaves the computer; check
   old tables well in 4 Validate.

**Example to try it**: `DietMiner/example/` has an invented two-page paper
(`example_diet_paper.pdf`: a Spanish table for hake with %W, %N, %F and subtotal
rows, a French table for red mullet) and its answer key
(`example_answer_key.xlsx`, 20 records in the DATA_ENTRY columns). Add the PDF in
2 Sources, extract it, then 4 Validate > Compare with the answer key (reference
EX1). `make_example.R` rebuilds both. All values are made up.

**Instructions sent to the model (extraction contexts)**: what the model is told
to do lives in plain-text files in `DietMiner/context/`, not in the code.
`extraction_context_v1.md` is the original wording; `extraction_context_v2.md`
adds how to read the tables (a worked example), the usual mistakes and a check
before answering. Lines inside `<!-- -->` are notes for people and are not sent;
`{{pages}}` is replaced by the pages read. Pick the version in 4 Extract
(*Instructions*). To improve it: in 5 Validate > **Compare contexts**, start from a
version, change one thing, save it under a new name (it goes to
`<out_dir>/dietminer/contexts/`; versions are never overwritten), then compare
the versions on a source with an answer key. Each version is scored by recall
(records of the key it found), precision (records it read that are in the key)
and values within 5 points; readings are cached, so a version is paid for once,
and every comparison is added to `context_comparisons.csv`. Each record's log
keeps the version id (name and a short checksum of the text), so any extraction
can be traced to the exact instructions used. Keep the worked example free of
the species in your answer key, or the comparison measures memory, not reading.

Packages: shiny, bslib, DT, data.table, ggplot2, httr2, jsonlite, pdftools,
qpdf, png, base64enc, readxl, openxlsx. Works on Windows and macOS.

**Monthly literature screening**: `DietMiner/screen_literature.R` searches
OpenAlex and Crossref with the saved searches in
`<out_dir>/dietminer/screening/searches.csv` (made on the first run; one search
per row, predators separated by `|`), leaves out what is already in the database
or was reported in an earlier run, drops human-nutrition papers ("Mediterranean
diet"), and, with a Claude API key in `~/.Renviron`, sorts the rest into include,
maybe or exclude with the screening context in `DietMiner/context/screening/`
(edit a copy to change the rules). It writes `<date>_new_papers.md` to read and
`<date>_new_papers.csv` with the reasons. The AI decisions are a first sort:
open the *include* and *maybe* papers before adding them in 2 Find.

Run it by hand from the repository folder (`Rscript DietMiner/screen_literature.R`),
or let your computer run it on the 1st of each month:

- macOS: `crontab -e`, then add the line
  `0 10 1 * * cd ~/Documents/GitHub/EwE-toolkit && Rscript DietMiner/screen_literature.R >> /tmp/dietminer_screening.log 2>&1`
  (use the full path that `which Rscript` gives; if the log says "Operation not
  permitted", give `cron` Full Disk Access in System Settings > Privacy & Security).
- Windows (Command Prompt):
  `schtasks /create /sc monthly /d 1 /st 10:00 /tn "DietMiner screening" /tr "\"C:\Program Files\R\R-4.5.1\bin\Rscript.exe\" \"C:\path\to\EwE-toolkit\DietMiner\screen_literature.R\""`
  (your R version and folder).

The computer has to be on at that time; a missed month is caught up at the next
run, because each run searches from the date of the last one.
