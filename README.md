# WMed_EwE

<p>
<img src="WMed-EwEbuilder/images/wmed_ewebuilder_logo_map4.png" alt="WMed-EwEbuilder" height="64">
<img src="WMed-EwEbuilder/images/dietminer_logo.png" alt="DietMiner" height="64">
<img src="WMed-EwEbuilder/images/ecospacerunner_logo.png" alt="EcospaceRunner" height="64">
</p>

*An Ecopath with Ecosim (EwE) tool suite for the Western Mediterranean: build the inputs, mine diets from the literature, and run Ecospace simulations.*

Created by: Daniel Vilas (iMARES, ICM-CSIC)

## The tools

Each tool has its own folder and README. Start them all from one place: `source("start.R")` (see [How to use it](#how-to-use-it)).

| Tool | What it does | Start |
|---|---|---|
| [**WMed-EwEbuilder**](WMed-EwEbuilder/README.md) | Builds the EwE inputs for the Western Mediterranean (GSAs 1-12) or any region inside it: biomass, fisheries, P/B, Q/B, traits, diets, environmental drivers and Ecospace maps | Render `WMed-EwEbuilder/WMed-EwEbuilder.qmd` |
| [**DietMiner**](DietMiner/README.md) | Diets of marine organisms from the scientific and grey literature: finds papers, reads their diet data with AI, validates it and writes it in the format of the diet database | `shiny::runApp("DietMiner")` |
| [**EcospaceRunner**](EcospaceRunner/README.md) | Ecospace simulations in space and time under different parameter configurations: single runs, batches, maps and comparisons | `shiny::runApp("EcospaceRunner")` |
| [**ValidEwE**](ValidEwE/README.md) *(planned)* | Validation of Ecopath, Ecosim and Ecospace results | - |

## How they connect

WMed-EwEbuilder writes the inputs (workbook, EwE import files, driver maps, response functions) to the output folder. EcospaceRunner runs Ecospace with those driver maps and response functions. DietMiner adds diet records to the diet database that WMed-EwEbuilder reads for the diet matrix. ValidEwE will check the results of the runs against the data.

All tools find the three folders (this repository, the shared data folder, the output folder) with `WMed-EwEbuilder/wmed_paths.R`, and share the common grids (`grids/`, made by `WMed-EwEbuilder/05g_common_grids.R`) so driver maps and Ecospace outputs line up between projects.

## Repository structure

```
WMed-EwEbuilder/        the input builder: pipeline steps 01-07, the interactive page, shared functions (lib_*.R),
                        wmed_paths.R, lib_ewe_runner.R (EwE runner, used by EcospaceRunner), logos (images/)
DietMiner/              diet mining app (app.R, lib_dietminer.R, example/)
EcospaceRunner/         Ecospace simulation app (app.R)
ValidEwE/               validation app (planned)
shared/                 suite_style.R (the look shared by the apps) and home/ (the suite home that start.R opens)
start.R                 starts the suite home: source("start.R")
grids/                  common grids (made by WMed-EwEbuilder/05g_common_grids.R)
gsa_export/             GFCM GSA shapefile and GeoJSON
data/                   small reference data kept with the code
config.R.example        template for config.local.R (your folders; git-ignored)
CITATION.cff            how to cite the code
ewe_infography.png      workflow figure of WMed-EwEbuilder (references: ewe_infography_references.md)
```

## How to use it

**Once per computer**

1. Install R (>= 4.3) and RStudio (Quarto comes with it). For EcospaceRunner also Docker Desktop.
2. Clone this repository (GitHub Desktop: *File > Clone repository*) and double-click `WMed_EwE.Rproj`.
3. Install the packages, then restart R (*Session > Restart R*):
   ```r
   source("WMed-EwEbuilder/install_packages.R")
   ```
4. Ask for access to the shared data folder (pCloud "EwE Western Med 2026"); the folders are found by themselves on each computer.

**Every time**

1. Double-click `WMed_EwE.Rproj`.
2. In the R console:
   ```r
   source("start.R")
   ```
3. The suite home opens in your browser, with one card per tool. Click **Open** on the tool you need: it starts in the background and opens in a new tab (the first start of the WMed-EwEbuilder page renders it, 1-3 minutes). Several tools can be open at once.
4. Keep R open while you work. The tools stop when you close R, or with **Stop** on their card.

Each tool can also be started on its own: the WMed-EwEbuilder page with **Run Document** on `WMed-EwEbuilder/WMed-EwEbuilder.qmd` in RStudio, the apps with `shiny::runApp("DietMiner")` or `shiny::runApp("EcospaceRunner")`. The data, outputs and first-run steps of the builder are in the [WMed-EwEbuilder README](WMed-EwEbuilder/README.md).

## How to cite

Cite the code with the metadata in `CITATION.cff` (GitHub shows it under **Cite this repository**).

## Contact

Daniel Vilas, iMARES group, Institut de Ciències del Mar (ICM-CSIC), Barcelona. Questions and bugs: open an issue on GitHub.
