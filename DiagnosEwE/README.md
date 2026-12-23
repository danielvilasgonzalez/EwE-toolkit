# DiagnosEwE

<img src="../WMed-EwEbuilder/images/diagnosewe_logo.png" alt="DiagnosEwE" height="80">

Part of the [EwE-toolkit](../README.md). Diagnostics of Ecopath, Ecosim and Ecospace models: what to look at before balancing a model, how well a run fits the time series, and how well it places the biomass in space. It changes nothing in the model.

Start it from R with the repository folder as the working directory:

```r
shiny::runApp("DiagnosEwE")
```

or with its card on the suite's home page (`source("start.R")`).

## Ecopath (available)

- **1 Model**: the model to check. Either the EwE files of any EwE model (in EwE: File > Export model to CSV; the folder needs `*-Basic_input.csv` and `*-Diet_composition.csv`, and `*-Landings.csv` and `*-Discards.csv` add the catch), or the WMed-EwEbuilder workbook. The builder's `ewe_import` folder and workbook are filled in by default.
- **2 Groups**: one row per group with its inputs and what EwE derives from them: trophic level, catch, F, predation mortality, EE (split into predation and catch), P/Q, R/A, R/B, diet sum, cannibalism, its main predators, and flags. Red: EwE cannot balance the group as it is. Yellow: unusual.
- **3 PREBAL**: biomass, P/B and Q/B against trophic level (log scale, fitted slope with its 95% interval), the biomass span, P/Q of every group, and the groups well off each slope.
- **4 Balance**: EE of every group, whether predation or catch drives it, and who eats the groups above 1.
- **5 Report**: all tables (csv, `;` columns, `,` decimals), figures (png) and a README in one zip.

The rules and their limits are in `CHECK_LIMITS` at the top of `lib_ecopath_checks.R`, from Heymans et al. (2016), *Ecological Modelling* 331: 173-184, [doi:10.1016/j.ecolmodel.2015.12.007](https://doi.org/10.1016/j.ecolmodel.2015.12.007), who summarise the PREBAL diagnostics of Link (2010), *Ecological Modelling* 221, [doi:10.1016/j.ecolmodel.2010.03.012](https://doi.org/10.1016/j.ecolmodel.2010.03.012). Two choices are our own and marked ASSUMPTION there: mammals, birds and turtles keep their low P/Q without a warning, and "well off a slope" means a standardised residual beyond 2.

The same checks feed the "Ecopath inputs explorer" of the WMed-EwEbuilder page.

From R, without the app:

```r
source("DiagnosEwE/lib_ecopath_checks.R")
x  <- ecopath_read_ewe_csv("path/to/ewe_files")   # or ecopath_read_inputs("ecopath_ecosim_inputs.xlsx")
ch <- ecopath_input_checks(x)                      # one row per group, with flags
pb <- ecopath_prebal(x, ch)                        # slopes, span, groups off the slopes
```

## Ecosim (available)

**5 Ecosim**: the fit of a run to the time series it should reproduce. Give the Ecosim output folder of a run (`Biomass_annual.csv`, `Catch_annual.csv`, as EwE and EcospaceRunner write them; the newest EcospaceRunner run is filled in) and the observed series (an EwE time-series csv, or the WMed-EwEbuilder workbook, sheet `Ecosim_ts`). Per series: q (fitted for relative series, 1 for absolute series and catches), SS of the log residuals as EwE computes it, weighted SS, modelling efficiency (MEF), correlation, reliability index, bias; with hold-out years, the same for the years after the fit; AIC and AICc with the number of parameters estimated. Figures: observed and predicted for every series.

## Ecospace (available)

**6 Ecospace**: where a run puts the biomass against where it is observed. Give the run's maps (`EcospaceMapBiomass-<group>-<step>.asc`) and the observed distributions: a folder of .asc maps on the run's grid, named by group, or a csv of points (`lon, lat, group, value`, e.g. survey densities, averaged by cell). Only the pattern is compared (each map as shares of its total): Schoener's overlap D, rank correlation, MEF of the shares, distance between the centres of gravity, hotspot match; maps of observed, predicted and their difference.

From R: `ecosim_fit(ecosim_read_obs(f), ecosim_read_pred(dir), holdout_from = 2015)` and `ecospace_fit(ecospace_read_pred(dir), ecospace_read_obs(path, grid))`; definitions and references in the headers of `lib_ecosim_checks.R` and `lib_ecospace_checks.R`.

**7 Report**: the tables and figures of every check run in the session, in one zip.

## Next

- Ecosim: fit several runs at once (EcospaceRunner batches) and rank them by AICc.
- Ecospace: cross-validation by area (fit on some GSAs, check on the others).
