# EwE-toolkit: notes for Claude

Read this before working in the repository.

## Tools to use

- **Figures**: every ggplot2 figure uses the shared style in `shared/figure_style.R`
  (`wm_theme()`, `wm_theme_map()`, `wm_fg_colours()`, `wm_diverging()`, `wm_save()`).
  When making or reviewing a figure, also apply the rules of the Claude Science
  figure skills (`claude-science:sci-core-figure-style`; `sci-core-figure-composer`
  for multi-panel figures; `sci-core-figure-review` for a paper's figure set) and the
  Scientific Visualization skill: final size set first (89 mm column, 183 mm page),
  three text sizes, colour-blind-safe palettes, uncertainty shown, n stated, the
  saved picture checked by eye. Do not add another theme or palette.
- **Code navigation**: use the Graphify plugin (repository id
  `danielvilasgonzalez/EwE-toolkit`) to find where a function is defined, who calls
  it and what a change affects, before reading files by hand. Graphify answers from
  the last indexed commit: check the local file before editing.
- **Literature**: `claude-science:sci-core-lit-review`; every DOI checked, papers not
  read in full marked as such. Never invent a value or a reference.

## Rules of the project

- CSV files: `;` separator, `,` decimal.
- Plots: white background, large text; maps with no blank margin.
- Code: easy for people to read and change; headers keep "Created by: Daniel Vilas";
  no personal names or dates in comments. Parse-check and run the tests
  (`tests/testthat`) before handing code over.
- Users work on macOS and Windows: project-relative paths, `config.R` for folders.
- Never put API keys or credentials (Claude, Scopus, Copernicus) in code, logs or outputs.
- Never put content of the group's internal diet database (`Database_diets_FINAL.accdb`)
  in the repository or in shareable outputs; use the example tables.
- MAPAMED (CC BY-NC-SA) and WDPA (Protected Planet terms) data stay in pCloud
  (`data/Complementary data/protected_areas/`), never in this EUPL repository.
- Ecopath, Ecosim and Ecospace calculations must follow EwE's own definitions
  (Christensen & Walters 2004; Heymans et al. 2016); files written for EwE follow
  EwE's own export and import layouts.
- Literature values used by the pipeline go in the override tables in pCloud
  (`data/Complementary data/...`) with their full reference, not hard-coded.
