# EwE-toolkit: tools for Ecopath with Ecosim ecosystem modelling

*A suite of tools to build, feed, run and check Ecopath with Ecosim (EwE) models of the Western Mediterranean Sea.*

Created by: Daniel Vilas (iMARES, ICM-CSIC)

All the tools open from one place: `source("start.R")` (see [How to use it](#how-to-use-it)). Each has its own folder and README.

## The main tool: WMed-EwEbuilder

<img src="WMed-EwEbuilder/images/wmed_ewebuilder_logo_map4.png" alt="WMed-EwEbuilder" width="480">

WMed-EwEbuilder turns survey, fisheries, literature and ocean-model data into the inputs of an EwE model of the Western Mediterranean (GSAs 1-12) or of any region inside it: biomass, fisheries (landings, discards, effort, fleets), P/B, Q/B, traits, diets, environmental drivers and Ecospace maps. It writes one workbook ready to import into EwE, a CSV and a plot for every step, a validation report and a record of each run, from an interactive page that also documents every method and source.

[Read more: WMed-EwEbuilder README](WMed-EwEbuilder/README.md)

## The other tools

<a href="DietMiner/README.md"><img src="WMed-EwEbuilder/images/dietminer_logo.png" alt="DietMiner" width="420"></a>

Diets of marine organisms from the scientific and grey literature: checks what the diet database holds, finds new papers, reads their diet data with AI, validates it and adds it to the database. [Read more: DietMiner README](DietMiner/README.md)

<a href="EwERunner/README.md"><img src="WMed-EwEbuilder/images/ewerunner_logo.png" alt="EwERunner" width="420"></a>

Ecosim (time) and Ecospace (space and time) runs under different parameter configurations: single runs, batches, maps, comparisons, and a link to DiagnosEwE to check each run. [Read more: EwERunner README](EwERunner/README.md)

<a href="DiagnosEwE/README.md"><img src="WMed-EwEbuilder/images/diagnosewe_logo.png" alt="DiagnosEwE" width="420"></a>

Diagnostics of Ecopath, Ecosim and Ecospace models: Ecopath before balancing (flags for each group, PREBAL checks across trophic levels, ecotrophic efficiency and what drives it), the fit of Ecosim runs to the time series (skill, hold-out years, AIC) and of Ecospace runs to observed distributions, and a report. [Read more: DiagnosEwE README](DiagnosEwE/README.md)

<a href="MSEwE/README.md"><img src="WMed-EwEbuilder/images/msewe_logo.png" alt="MSEwE" width="420"></a>

Management strategy evaluation of EwE models in a closed loop: each year the stock is assessed with error, a harvest rule sets fishing, governance (compliance and inertia, as in Armitage et al. 2019) turns it into the fishing that happens, and the model runs one more year in Rpath. Operating models x rules x governance grid x replicates, with performance measures and trajectories; chosen cases go to Ecospace in EwERunner. [Read more: MSEwE README](MSEwE/README.md)

## How they connect

WMed-EwEbuilder writes the inputs (workbook, EwE import files, driver maps, response functions) to the output folder. EwERunner runs Ecosim and Ecospace with those driver maps and response functions. DietMiner adds diet records to the diet database that WMed-EwEbuilder reads for the diet matrix. DiagnosEwE checks the Ecopath model that WMed-EwEbuilder writes (or any EwE model exported to CSV) before balancing.

All tools find the three folders (this repository, the shared data folder, the output folder) with `WMed-EwEbuilder/wmed_paths.R`, and share the common grids (`grids/`, made by `WMed-EwEbuilder/05g_common_grids.R`) so driver maps and Ecospace outputs line up between projects.

## Repository structure

```
WMed-EwEbuilder/        the input builder: pipeline steps 01-07, the interactive page, shared functions (lib_*.R),
                        wmed_paths.R, lib_ewe_runner.R (EwE runner, used by EwERunner), logos (images/)
DietMiner/              diet mining app (app.R, lib_dietminer.R, example/)
EwERunner/         Ecospace simulation app (app.R)
DiagnosEwE/             diagnostics of EwE models (Ecopath first)
MSEwE/                  closed-loop management strategy evaluation (Rpath)
shared/                 suite_style.R (the look shared by the apps) and home/ (the suite home that start.R opens)
start.R                 starts the suite home: source("start.R")
tests/testthat/         automated tests of the apps and shared functions: testthat::test_dir("tests/testthat")
CONTRIBUTING.md         how to change the code: conventions, tests, commits
grids/                  common grids (made by WMed-EwEbuilder/05g_common_grids.R)
gsa_export/             GFCM GSA shapefile and GeoJSON
data/                   small reference data kept with the code
config.R.example        template for config.local.R (your folders; git-ignored)
CITATION.cff            how to cite the code
ewe_infography.png      workflow figure of WMed-EwEbuilder (references: ewe_infography_references.md)
```

## User guides

Step-by-step guides with screenshots, what to press and what you get, in [docs/guides](docs/guides):

| Guide | What it covers |
|---|---|
| [Start here](docs/guides/00_EwE-toolkit_start_here.pdf) | install once, open the tools, how they fit together, where files are |
| [WMed-EwEbuilder](docs/guides/01_WMed-EwEbuilder_guide.pdf) | the setup cards, running the pipeline, the results explorers and how to read the figures |
| [DietMiner](docs/guides/02_DietMiner_guide.pdf) | diet database, finding papers, documents, AI extraction and validation |
| [EwERunner](docs/guides/03_EwERunner_guide.pdf) | Docker, model, scenarios, runs, results, comparing runs and batches |
| [DiagnosEwE](docs/guides/04_DiagnosEwE_guide.pdf) | Ecopath checks before balancing, Ecosim fit, Ecospace maps and time series, report |
| [MSEwE](docs/guides/05_MSEwE_guide.pdf) | concepts (closed loop, harvest rules, compliance, inertia), the tabs step by step, reading the governance grid, two engines |

## How to use it

**Once per computer**

1. Install R (>= 4.3) and RStudio (Quarto comes with it). For EwERunner also Docker Desktop.
2. Clone this repository (GitHub Desktop: *File > Clone repository*) and double-click `EwE-toolkit.Rproj`.
3. Install the packages, then restart R (*Session > Restart R*):
   ```r
   source("WMed-EwEbuilder/install_packages.R")
   ```
4. Ask for access to the shared data folder (pCloud "EwE Western Med 2026"); the folders are found by themselves on each computer.

**Every time**

1. Double-click `EwE-toolkit.Rproj`.
2. In the R console:
   ```r
   source("start.R")
   ```
3. The suite home opens in your browser, with one card per tool. Click **Open** on the tool you need: it starts in the background and opens in a new tab (the first start of the WMed-EwEbuilder page renders it, 1-3 minutes). Several tools can be open at once.
4. Keep R open while you work. The tools stop when you close R, or with **Stop** on their card.

Each tool can also be started on its own: the WMed-EwEbuilder page with **Run Document** on `WMed-EwEbuilder/WMed-EwEbuilder.qmd` in RStudio, the apps with `shiny::runApp("DietMiner")` or `shiny::runApp("EwERunner")`. The data, outputs and first-run steps of the builder are in the [WMed-EwEbuilder README](WMed-EwEbuilder/README.md).

## License

European Union Public Licence v. 1.2 (EUPL-1.2), the licence of the EwE runner the toolkit uses (Eii.Ecopath.Runner). See [`LICENSE`](LICENSE).

## How to cite

Cite the code with the metadata in `CITATION.cff` (GitHub shows it under **Cite this repository**).

## Contact

Daniel Vilas, iMARES group, Institut de Ciències del Mar (ICM-CSIC), Barcelona. Questions and bugs: open an issue on GitHub.
