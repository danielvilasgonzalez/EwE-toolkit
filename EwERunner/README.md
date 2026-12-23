# EwERunner

<img src="../WMed-EwEbuilder/images/ewerunner_logo.png" alt="EwERunner" height="80">

Part of the [EwE-toolkit](../README.md). Start it from R with the repository folder as the working directory: `shiny::runApp("EwERunner")`, or with the EwERunner button of the WMed-EwEbuilder page.

`EwERunner/app.R` runs Ecosim (time only: choose "None (Ecosim only)" as Ecospace scenario) and Ecospace (space and time) models under
different parameter configurations and shows and compares the simulations;
it does not build inputs. It uses the EwE automation runner
([Eii.Ecopath.Runner](https://github.com/Official-EwE/Eii.Ecopath.Runner),
EUPL-1.2) in Docker:

```r
shiny::runApp("EwERunner")
```

- Needs Docker Desktop (docker.com) running; works on Windows and macOS.
  Windows: Docker Desktop with WSL 2 (its default), nothing else to set.
  Mac with an Apple chip (M1-M4): in Docker Desktop, Settings > General,
  choose Apple Virtualization framework and tick "Use Rosetta for
  x86_64/amd64 emulation" (without it Ecospace stops). Intel Mac: nothing
  else to set.
- Tabs: **Model** (the model folder with the `.eiixml` model and its files;
  or the runner's example model, Anchovy Bay), **Scenario** (scenarios,
  years, fleet effort, closures, driver file; 05b driver maps and 05c
  response functions of this pipeline), **Run** (runs in the background,
  with its log), **Results** (time series and maps) and **Compare** (two
  runs, maps and their difference) and **Batch** (all runs of a batch:
  time series, % change against a reference run, table).
- Driver maps: a driver dataset of the model can take the 05b maps
  (resampled onto the model's map grid when the grids differ) and/or be
  changed (add or multiply every value, e.g. temperature +1). Results >
  Inputs used shows what EwE reports it used for each layer and the maps
  the run read.
- Batch: give several values (fleet effort, closures, driver changes, 05b
  and 05c on/off, years); every combination is one run, run a few at a time.
- Runs are kept in `out_dir/ewe_runs/`. Functions: `WMed-EwEbuilder/lib_ewe_runner.R`;
  `WMed-EwEbuilder/07_ewe_runner_test.R` tests the runner on its example model.
