## EwE tool suite - DietMiner. This file: apps/DietMiner/example/make_example.R
## =================================================================
## make_example.R
## Created by: Daniel Vilas
##
## An invented example to see how DietMiner works and to check its
## validation: a two-page "paper" (example_diet_paper.pdf) with two diet
## tables in two languages, and the answer key (example_answer_key.xlsx):
## the records a curator would enter from it, in the metaweb DATA_ENTRY
## columns. All values are made up; the source says so on every page.
##
##   Table 1 (Spanish)  Merluccius merluccius: %W, %N, %F, subtotal rows
##                      (Crustacea, Peces) that must not be exported
##   Table 2 (French)   Mullus barbatus, spring: %W, %F, genus-level and
##                      group prey (polychaetes, unidentified debris)
##
## Use: DietMiner > 2 Sources: add example_diet_paper.pdf; 3 Extract;
## 4 Validate > Compare with the answer key: example_answer_key.xlsx,
## reference EX1. Every value of the key is printed in the PDF, so a
## perfect reading finds 20 of 20 records with no difference.
## Run from the repository folder: source("apps/DietMiner/example/make_example.R")
## =================================================================

suppressPackageStartupMessages({ library(data.table) })
.ex_dir <- if (file.exists("apps/DietMiner/example")) "apps/DietMiner/example" else "."
source(file.path(dirname(normalizePath(.ex_dir)), "lib_dietminer.R"))

REF <- "Example, A. & Invented, B. (2024) Diet of hake and red mullet in the western Mediterranean (invented data to test DietMiner). Example Journal of Marine Diets 1: 1-2."
## table 1: name as printed, code, %W, %N, %F, subtotal
t1 <- data.table(
  printed = c("Crustacea", "  Pasiphaea sivado", "  Chlorotocus crassicornis", "  Alpheus glaber", "  Solenocera membranacea",
              "  Goneplax rhomboides", "  Euphausiacea", "Peces", "  Engraulis encrasicolus", "  Sardina pilchardus",
              "  Micromesistius poutassou", "  Peces no identificados", "Restos no identificados"),
  code = c(NA, "Pasi_siv", "Chlo_cra", "Alph_gla", "Sole_mem", "Gone_rho", "Euph_ord", NA, "Engr_enc", "Sard_pil", "Micr_pou", "Fish_grp", "Unid_grp"),
  W = c(31.5, 14.2, 6.8, 4.1, 3.9, 1.6, 0.9, 67.4, 24.6, 18.3, 15.9, 8.6, 1.1),
  N = c(58.0, 27.5, 12.1, 9.6, 5.2, 2.4, 1.2, 40.3, 11.7, 6.5, 9.8, 12.3, 1.7),
  F = c(61.2, 30.4, 15.0, 11.7, 7.9, 4.2, 3.3, 52.8, 16.8, 9.8, 12.6, 21.0, 6.5),
  subtotal = c(TRUE, rep(FALSE, 6), TRUE, rep(FALSE, 5)))
t2 <- data.table(
  printed = c("Lumbrineris sp.", "Ampelisca sp.", "Amphipodes (autres)", "Alpheus glaber", "Goneplax rhomboides",
              "Bivalves", "Nucula sp.", "Polych\u00e8tes non identifi\u00e9s", "D\u00e9bris non identifi\u00e9s"),
  code = c("Lumb_gns", "Ampe_gns", "Amph_ord", "Alph_gla", "Gone_rho", "Biva_cls", "Nucu_gns", "Poly_cls", "Unid_grp"),
  W = c(22.4, 15.8, 9.7, 18.2, 11.6, 7.3, 5.9, 6.4, 2.7),
  F = c(34.4, 28.1, 19.8, 22.9, 14.6, 12.5, 9.4, 17.7, 8.3))
stopifnot(abs(sum(t1[subtotal == FALSE, W]) - 100) < 0.05, abs(sum(t2$W) - 100) < 0.05)

## --- the PDF -----------------------------------------------------------------
pdf_file <- file.path(.ex_dir, "example_diet_paper.pdf")
dev <- if (capabilities("cairo")) grDevices::cairo_pdf else grDevices::pdf
dev(pdf_file, width = 8.27, height = 11.69, onefile = TRUE)
page <- function(lines, table, head, foot_no) {
  graphics::par(mar = c(0, 0, 0, 0)); graphics::plot.new()
  graphics::text(0.5, 0.975, "EXAMPLE - INVENTED DATA TO TEST DIETMINER (not a real study)", cex = 0.8, col = "firebrick", font = 2)
  y <- 0.94
  for (l in lines) { graphics::text(0.07, y, l$t, adj = 0, cex = l$cex %||% 0.85, font = l$font %||% 1); y <- y - (l$dy %||% 0.022) }
  y <- y - 0.01
  graphics::text(0.07, y, head, adj = 0, cex = 0.82, font = 2); y <- y - 0.035
  cols <- names(table)
  xs <- c(0.07, seq(0.58, 0.58 + 0.12 * (length(cols) - 2), by = 0.12))
  graphics::segments(0.07, y + 0.015, 0.93, y + 0.015)
  for (k in seq_along(cols)) graphics::text(xs[k], y, cols[k], adj = 0, cex = 0.85, font = 2)
  graphics::segments(0.07, y - 0.012, 0.93, y - 0.012); y <- y - 0.032
  for (i in seq_len(nrow(table))) {
    for (k in seq_along(cols)) {
      v <- table[[k]][i]
      graphics::text(xs[k], y, if (is.numeric(v)) formatC(v, format = "f", digits = 1, decimal.mark = ",") else v, adj = 0, cex = 0.85,
                     font = if (k == 1 && !startsWith(as.character(table[[1]][i]), " ")) 2 else 1)
    }
    y <- y - 0.026
  }
  graphics::segments(0.07, y + 0.012, 0.93, y + 0.012)
  graphics::text(0.5, 0.03, foot_no, cex = 0.8)
}
page(list(list(t = "Diet of hake and red mullet in the western Mediterranean", cex = 1.25, font = 2, dy = 0.035),
          list(t = "A. Example and B. Invented (2024). Example Journal of Marine Diets 1: 1-2.", cex = 0.85, dy = 0.04),
          list(t = "Resumen. Se analizaron los contenidos estomacales de la merluza (Merluccius merluccius) capturada"),
          list(t = "con arrastre de fondo en el golfo de Le\u00f3n entre 2019 y 2020 (n = 214 est\u00f3magos con alimento; LT 12-38 cm)."),
          list(t = "La dieta se expresa en porcentaje en peso (%P), en n\u00famero (%N) y frecuencia de aparici\u00f3n (%F)."),
          list(t = "Los grupos Crustacea y Peces son sumas de las presas que siguen.", dy = 0.03)),
     t1[, .(Presa = printed, `%P` = W, `%N` = N, `%F` = F)],
     "Tabla 1. Composici\u00f3n de la dieta de Merluccius merluccius, golfo de Le\u00f3n, 2019-2020.", "1")
page(list(list(t = "R\u00e9gime alimentaire du rouget de vase (Mullus barbatus) en mer Catalane, au printemps 2021", font = 2),
          list(t = "(n = 96 estomacs pleins; LT 10-21 cm; chalut de fond, 50-120 m). %P : pourcentage pond\u00e9ral ;"),
          list(t = "%F : fr\u00e9quence d'occurrence. Les valeurs sont celles de l'ensemble des individus.", dy = 0.03)),
     t2[, .(Proie = printed, `%P` = W, `%F` = F)],
     "Tableau 2. R\u00e9gime alimentaire de Mullus barbatus, mer Catalane, printemps 2021.", "2")
grDevices::dev.off()

## --- the answer key (DATA_ENTRY columns) ------------------------------------------
k1 <- t1[subtotal == FALSE, .(Code_predator = "Merl_mer", Code_prey = code, predator_number = 214L, WEIGHT = W, NUMBER = N, FREQUENCY = F,
                              Data = 1L, `Size_measure (cm)` = "TL", `Min_Size (cm)` = 12, `Max_Size (cm)` = 38, Method = 3L,
                              Beginning_year = 2019L, End_year = 2020L, Region_specific = "Golfo de Le\u00f3n", Season = NA_character_,
                              Comments = paste0("Table 1, prey as printed '", trimws(printed), "'"))]
k2 <- t2[, .(Code_predator = "Mull_bar", Code_prey = code, predator_number = 96L, WEIGHT = W, NUMBER = NA_real_, FREQUENCY = F,
             Data = 1L, `Size_measure (cm)` = "TL", `Min_Size (cm)` = 10, `Max_Size (cm)` = 21, Method = 3L,
             Beginning_year = 2021L, End_year = 2021L, Region_specific = "mer Catalane", Season = "2",
             Comments = paste0("Table 2, prey as printed '", printed, "'"))]
key <- rbind(k1, k2)
key[, `:=`(Reference = REF, `Year of publication` = 2024L, `pdf (yes/no)` = "yes", test_id = "EX1")]
for (k in setdiff(DM_COLUMNS, names(key))) key[, (k) := NA]
setcolorder(key, c(DM_COLUMNS, "test_id"))
writexl::write_xlsx(list(answer_key = key,
                         references = data.table(test_id = "EX1", reference = REF, tests = "two languages, %W %N %F, subtotal rows, group prey, season",
                                                 records = nrow(key), pdf_file = basename(pdf_file))),
                    file.path(.ex_dir, "example_answer_key.xlsx"))
message("[example] ", pdf_file, " and example_answer_key.xlsx (", nrow(key), " records) written in ", .ex_dir)
