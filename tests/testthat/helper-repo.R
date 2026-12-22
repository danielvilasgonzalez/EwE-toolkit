## Helpers for the tests of the WMed_EwE tool suite.
## Created by: Daniel Vilas
## Run all tests from the repository folder:  testthat::test_dir("tests/testthat")
suppressPackageStartupMessages(library(data.table))
repo_root <- function() {
  d <- normalizePath(testthat::test_path("."), mustWork = FALSE)
  for (i in 1:6) { if (file.exists(file.path(d, "start.R")) && dir.exists(file.path(d, "shared"))) return(d); d <- dirname(d) }
  stop("Repository folder not found above ", testthat::test_path("."))
}
REPO <- repo_root()
## a small invented diet database (no real records), as a folder of CSV tables
make_test_db <- function(dir = tempfile("dietdb")) {
  dir.create(dir)
  fwrite(data.table(Code_species = c("Merl_mer", "Engr_enc", "Pasi_siv", "Fish_grp", "Detr_grp"),
                    Scientific_name = c("Merluccius merluccius", "Engraulis encrasicolus", "Pasiphaea sivado", "Fish", "Detritus"),
                    Family = c("Merlucciidae", "Engraulidae", "Pasiphaeidae", NA, NA),
                    Common_name = c("European hake", "European anchovy", NA, NA, NA)), file.path(dir, "Species_data.csv"))
  fwrite(data.table(Code_region = c(5, 6), Region = c("Gulf of Lions", "Balearic Sea")), file.path(dir, "Region.csv"))
  fwrite(data.table(Code_diet = 1:4, Diet_method = c("Stable isotopes", "Visual observations", "Stomach content", "Others")), file.path(dir, "Diet_method.csv"))
  fwrite(data.table(Code_data = 0:4, Study_data = c("Unknown", "Adults and juveniles", "Adults", "Juveniles", "Larvae")), file.path(dir, "Collecting_data_codes.csv"))
  fwrite(data.table(ID = 1:2, Code_predator = "Merl_mer", Code_prey = c("Engr_enc", "Pasi_siv"), `%_weight_prey` = c(60, 40),
                    `%_volume_prey` = NA, `%_both_prey` = NA, Ocurrence = c(30, 20), Data = 2, Method = 3, Beginning_year = 2001,
                    End_year = 2002, Region = 5, Reference = "Invented A, Example B (2003). Diet of hake in an invented sea. Example Journal 1: 1-2"),
         file.path(dir, "Diets_data.csv"))
  dir
}
