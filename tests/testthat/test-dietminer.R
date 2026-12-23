## DietMiner: matching to the database, codes, checks and export layout
source(file.path(REPO, "DietMiner", "lib_dietminer.R"), local = TRUE)

test_that("the title is taken out of a citation", {
  expect_equal(dm_ref_title("Smith, A. (1998). Food of hake in the Med. MEPS 171"), "Food of hake in the Med")
  expect_equal(dm_ref_title("No year here"), "No year here")
})

test_that("works already in the database are found by DOI or title, and only those", {
  refs <- c("Cartes, J. E. (1998). Food consumption by bathyal decapod crustacean assemblages in the western Mediterranean. MEPS 171. doi:10.3354/meps171221")
  h <- dm_in_database(c("Food consumption by bathyal decapod crustacean assemblages in the western Mediterranean", "Diet of red mullet in an invented bay of the sea", NA),
                      c(NA, NA, "10.3354/meps171221"), refs)
  expect_equal(h$in_database, c(TRUE, FALSE, TRUE))
  expect_true(all(is.na(dm_in_database("Short", NA, character(0))$db_reference)))
})

test_that("new codes follow the template style", {
  expect_equal(dm_new_code("Merluccius merluccius"), "Merl_mer")
  expect_equal(dm_new_code("Gobius sp."), "Gobi_gns")
  expect_equal(dm_new_code("Gobius", "spe"), "Gobi_spe")
})

test_that("the diet database is read as the template", {
  ref <- dm_read_template(make_test_db())
  expect_equal(ref$format, "database")
  expect_true(all(c("Code_predator", "Code_prey", "%_weight_prey", "Reference") %in% ref$columns))
  expect_true("Fish_grp" %in% ref$groups$Group_code)
  o <- dm_db_overview(ref)
  expect_equal(o$records, 2L); expect_equal(o$references, 1L); expect_equal(o$predators, 1L)
})

test_that("names become codes: scientific, common and printed names; no invented code for a family or a common name", {
  ref <- dm_read_template(make_test_db())
  rec <- data.table(predator_as_written = c("merluza", "Merluccius merluccius", "Merluccius merluccius", "Merluccius merluccius"),
                    predator_scientific = c(NA, "Merluccius merluccius", "Merluccius merluccius", "Merluccius merluccius"),
                    prey_as_written = c("boqueron", "Gobiidae", "peces n.i.", "Sepia elegans"),
                    prey_english = c("European anchovy", "gobies", "fish", NA),
                    prey_scientific = c(NA, "Gobiidae", NA, "Sepia elegans"),
                    prey_rank = c("species", "family", "group", "species"))
  r <- dm_codes(rec, ref)
  expect_equal(r$prey_code, c("Engr_enc", NA, "Fish_grp", "Sepi_ele"))
  expect_equal(r$prey_match, c("common name", "higher taxon", "English name", "new"))
  expect_true(is.na(r$predator_code[1]))                     # a common name alone gives no made-up code
  expect_equal(r$predator_code[2], "Merl_mer")
})

test_that("checks flag values out of range, diets not summing to 100 and fractions", {
  ref <- dm_read_template(make_test_db())
  rec <- data.table(rec_id = sprintf("r%04d", 1:4), predator_as_written = "hake", predator_code = "Merl_mer", predator_match = "name",
                    prey_as_written = c("a", "b", "c", "d"), prey_code = c("Engr_enc", "Pasi_siv", "Fish_grp", "Detr_grp"), prey_match = "name",
                    weight = c(30, 20, 15, 140), table = "Table 1", page = 3, method = 3, data_stage = 2, confidence = 0.9, is_subtotal = FALSE)
  v <- dm_validate(rec, list(year_publication = 2005), ref = ref)
  expect_equal(v$severity[4], "error")                       # 140 %
  expect_match(v$flags[1], "sums to 65")                     # 30+20+15, the 140 left out
  f <- dm_validate(data.table(rec_id = "r1", predator_as_written = "h", prey_as_written = "a", weight = 0.4, scale = "fraction",
                              prey_code = "Engr_enc", predator_code = "Merl_mer", prey_match = "name", predator_match = "name"), ref = ref)
  expect_equal(f$weight, 40)
  m <- dm_validate(data.table(rec_id = "r1", predator_as_written = "h", prey_as_written = "a", weight = 10, method = 5,
                              prey_code = "Engr_enc", predator_code = "Merl_mer", prey_match = "name", predator_match = "name"), ref = ref)
  expect_match(m$flags, "method code not in the template")   # metabarcoding has no code in this database
})

test_that("records go out in the columns of Diets_data", {
  ref <- dm_read_template(make_test_db())
  rec <- data.table(predator_code = "Merl_mer", prey_code = "Engr_enc", weight = 50, volume = NA, frequency = 20, data_stage = 2, method = 3,
                    beginning_year = 2019, end_year = 2020)
  de <- dm_data_entry(rec, list(), list(region_0 = "5", reference = "Ref (2024)"), ref$columns)
  expect_equal(names(de), ref$columns)
  expect_equal(de$`%_weight_prey`, 50); expect_equal(de$Ocurrence, 20); expect_equal(de$Region, "5"); expect_true(is.na(de$ID))
})

test_that("the example answer key compared with itself is found whole", {
  skip_if_not_installed("readxl")
  key <- as.data.table(readxl::read_excel(file.path(REPO, "DietMiner", "example", "example_answer_key.xlsx"), "answer_key"))
  b <- dm_benchmark(copy(key), key)
  expect_true(nrow(b$detail) >= nrow(key))
  expect_false(any(b$detail$match == "missed"))
})

test_that("prey groups: 'fish' only as a whole word, 'ray' not inside other words", {
  g <- data.table()
  expect_equal(.dm_group("fish remains", g), "Fish_grp"); expect_equal(.dm_group("teleosts", g), "Fish_grp")
  for (w in c("jellyfish", "cuttlefish", "starfish", "shellfish")) expect_false(identical(.dm_group(w, g), "Fish_grp"), info = w)
  expect_equal(.dm_group("rays and skates", g), "Elas_grp"); expect_false(identical(.dm_group("gray matter", g), "Elas_grp"))
  expect_equal(.dm_group("jellyfish", g), "Zoop_grp")    # gelatinous zooplankton
})

test_that("the benchmark compares the same measure only", {
  key <- data.table(Code_predator = "Merl_mer", Code_prey = "Engr_enc", WEIGHT = 60, VOLUME = NA, FREQUENCY = NA, Method = 3)
  mine <- data.table(Code_predator = "Merl_mer", Code_prey = "Engr_enc", WEIGHT = NA, NUMBER = 20, VOLUME = NA, FREQUENCY = NA, IRI = NA)
  b <- dm_benchmark(mine, key)
  expect_match(b$detail$match[1], "other measure \\(NUMBER\\)"); expect_true(is.na(b$detail$diff[1]))
  expect_equal(b$summary[measure == "  found, but another measure read"]$value, "1")
})

test_that("a diet whose %volume does not sum to 100 is flagged", {
  rec <- data.table(predator_as_written = "hake", prey_as_written = c("a", "b", "c"), prey_code = "x", predator_code = "y", volume = c(10, 10, 10), page = 1, table = "T1")
  v <- dm_validate(rec)
  expect_true(all(grepl("volume of this diet sums to 30", v$flags)))
})

test_that("extraction contexts: v1 is the built-in text, comments are not sent, pages are filled in, the id follows the text", {
  f1 <- file.path(REPO, "DietMiner", "context", "extraction_context_v1.md"); f2 <- file.path(REPO, "DietMiner", "context", "extraction_context_v2.md")
  expect_identical(enc2utf8(dm_prompt("3-9 of 20", context = f1)), enc2utf8(dm_prompt("3-9 of 20")))
  p2 <- dm_prompt("3-9 of 20", "Table 2 in Catalan", context = f2)
  expect_false(grepl("<!--", p2, fixed = TRUE)); expect_false(grepl("{{pages}}", p2, fixed = TRUE))
  expect_match(p2, "3-9 of 20", fixed = TRUE); expect_match(p2, "Table 2 in Catalan$")
  tmp <- tempfile(fileext = ".md"); writeLines(c(readLines(f2, encoding = "UTF-8"), "One more rule."), tmp)
  expect_false(identical(dm_context_read(f2)$id, dm_context_read(tmp)$id))
  expect_equal(dm_context_read(NULL)$id, DM_PROMPT_VERSION)
})

test_that("the worked example of the contexts shares no species with the example answer key", {
  skip_if_not_installed("readxl")
  key <- as.data.table(readxl::read_excel(file.path(REPO, "DietMiner", "example", "example_answer_key.xlsx"), "answer_key"))
  txt <- tolower(paste(vapply(dm_context_files(file.path(REPO, "DietMiner", "context")), function(f) paste(readLines(f, encoding = "UTF-8"), collapse = " "), ""), collapse = " "))
  gen <- unique(tolower(sub("_.*$", "", c(key$Code_predator, key$Code_prey))))
  gen <- gen[nchar(gen) == 4 & !gen %in% c("fish", "unid", "poly", "biva", "amph", "euph")]      # group codes are words, not species
  hits <- gen[vapply(gen, function(g) grepl(paste0("\\b", g, "[a-z]*\\b"), txt), logical(1))]
  expect_length(hits, 0)
})

test_that("contexts are scored on the answer key: recall, precision, and a reading is not paid twice", {
  skip_if_not_installed("readxl")
  key <- as.data.table(readxl::read_excel(file.path(REPO, "DietMiner", "example", "example_answer_key.xlsx"), "answer_key"))
  calls <- 0
  dm_extract <- function(pdf, engine, pages, chunk, model, key, url, context = NULL, ...) {   # stands in for the model: the key itself, half of it with the v1 context
    calls <<- calls + 1
    k <- copy(key0); if (identical(context$id, DM_PROMPT_VERSION) || grepl("v1", context$id)) k <- k[seq_len(nrow(k)) %% 2 == 0]
    list(study = list(), records = k[, .(predator_code = Code_predator, prey_code = Code_prey, weight = WEIGHT, number = NUMBER, frequency = FREQUENCY)],
         log = data.table(in_tokens = 100, out_tokens = 50, error = ""))
  }
  environment(dm_context_eval) <- environment()
  key0 <- key; pdf <- file.path(REPO, "DietMiner", "example", "example_diet_paper.pdf"); cache <- tempfile()
  ctx <- file.path(REPO, "DietMiner", "context", c("extraction_context_v1.md", "extraction_context_v2.md"))
  r <- dm_context_eval(pdf, key, ctx, ref = NULL, model = "test", cache_dir = cache)
  expect_equal(nrow(r), 2); expect_equal(r$recall[2], 1); expect_lt(r$recall[1], 1); expect_equal(r$precision[1], 1)
  dm_context_eval(pdf, key, ctx, ref = NULL, model = "test", cache_dir = cache)
  expect_equal(calls, 2)                                                       # the second comparison read the cache
})

test_that("AI screening: one decision per record, kept in order, with the context id; no key, no call", {
  skip_if_not_installed("httr2")
  ctx <- file.path(REPO, "DietMiner", "context", "screening", "screening_context_v1.md")
  x <- data.table(title = c("Diet of hake in the Gulf of Lion", "Growth of hake"), year = 2026L, journal = "J", abstract = c("stomach contents ...", NA))
  expect_error(dm_screen_ai(x, ctx, key = ""), "API key")
  sent <- NULL
  answer <- list(content = list(list(type = "tool_use", input = list(decisions = list(
    list(id = 2L, decision = "exclude", reason = "growth only"), list(id = 1L, decision = "include", reason = "stomach contents", predator = "Merluccius merluccius"))))))
  testthat::local_mocked_bindings(req_perform = function(req, ...) { sent <<- req$body$data
    httr2::response(status_code = 200, headers = list(`content-type` = "application/json"), body = charToRaw(jsonlite::toJSON(answer, auto_unbox = TRUE))) }, .package = "httr2")
  y <- dm_screen_ai(x, ctx, key = "test")
  expect_equal(y$ai_decision, c("include", "exclude")); expect_equal(y$ai_predator[1], "Merluccius merluccius")
  expect_match(y$ai_context[1], "^screening_context_v1@")
  expect_false(grepl("<!--", sent$messages[[1]]$content, fixed = TRUE)); expect_match(sent$messages[[1]]$content, "[2] Growth of hake", fixed = TRUE)
})

test_that("the extraction picker does not offer the screening context", {
  expect_false(any(grepl("screening", basename(dm_context_files(file.path(REPO, "DietMiner", "context"))))))
})
