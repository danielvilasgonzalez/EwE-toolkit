# MSEwE

<img src="../WMed-EwEbuilder/images/msewe_logo.png" alt="MSEwE" height="80">

Part of the [EwE-toolkit](../README.md). User guide with screenshots and the concepts explained: [docs/guides/05_MSEwE_guide.pdf](../docs/guides/05_MSEwE_guide.pdf). Closed-loop management strategy evaluation (MSE) of EwE models.
Start it from R with the repository folder as the working directory: `shiny::runApp("MSEwE")`, or from the suite home page.
Functions: `MSEwE/lib_mse.R` (the loop, with Rpath) and `MSEwE/lib_mse_ewe.R` (EwE itself as the engine, through EwERunner).

## What it does

Each simulated year:

1. the operating model (the EwE model run in Rpath) holds the true biomass of the managed stock;
2. an assessment estimates it with error (lognormal, CV and autocorrelation set by you);
3. a harvest rule sets F: status quo, F target with a biomass trigger (as in the EU western Mediterranean plan), closure below a share of B0 (Armitage et al. 2019), or an effort path such as fishing-day cuts;
4. **inertia** keeps part of last year's decision: allowed = inertia x last year + (1 - inertia) x rule;
5. the allowed F becomes effort of the fleets that catch the stock;
6. **compliance** turns allowed into actual effort per fleet: actual = allowed / compliance (when the fishery is closed, (1 - compliance) of the last open effort goes on);
7. Rpath runs the next year with that effort.

A design is operating models x rules x a compliance x inertia grid x replicates. The replicates differ in recruitment variability and assessment error. Results: probability below Blim, years closed, mean catch, catch variation (AAV), biomass / B0, by governance cell (as Fig. 3 of Armitage et al. 2019), and trajectories of any cell.

## Tabs

- **1 Model**: the EwE model (.eiixml) and its Ecosim scenario; Rpath balances it again; compare with EwE's Ecopath biomass, and run Ecosim in Rpath and in EwE with the same effort (needs Docker).
- **2 Operating models**: versions of the model with scaled vulnerabilities (v' = 1 + (v - 1) x scale), years, recruitment variability; B0 and Fmsy of each version, from its own equilibrium runs.
- **3 Management**: stock (several groups for stanzas), fleets, rules, assessment error, Blim.
- **4 Governance**: compliance and inertia values, compliance by fleet; size of the design.
- **5 Run**: the design runs in the background, with Rpath or with EwE itself; designs are kept in `<out_dir>/mse_runs/`.
- **6 Results**: governance grid per measure, trajectories of one cell, performance table.
- **7 To Ecospace**: the median effort of a cell by year, for runs in EwERunner (which takes one multiplier per fleet per run: the mean; the yearly csv for when the runner takes yearly effort). **Check this cell in EwE**: one replicate of the cell in Rpath, then its effort path run in EwE: if EwE gives the same biomass and catch, the loop's decisions hold for EwE too.

## Two engines

- **Rpath** (default): runs Ecosim one year at a time in R, about 0.1 s per 25-year replicate on Anchovy Bay, so the full design (operating models x rules x governance grid x replicates) is practical.
- **EwE itself**, through EwERunner (the official EwE engine in Docker). EwERunner runs Ecosim from its first year to its last in one go, so the loop restarts EwE every simulated year: the run for year t holds the efforts chosen so far, its last year gives the biomass that is assessed, and the effort chosen for year t is added to the next run. Ecosim is deterministic, so each restart repeats the earlier years (checked: `restart_check`). The effort of each run is written into a copy of the model file, as the monthly effort of each fleet in the Ecosim scenario; the stock's fleets take the path chosen by the loop, every other fleet its Ecopath effort. Cost: nyears + 1 EwE runs per replicate (about 5-10 s each), so use it for a few cases. With EwE: one operating model (the model's own vulnerabilities) and no recruitment variability (EwE runs as saved); replicates differ in assessment error.

Recommended use: the design in Rpath; a few key cells checked in EwE (tab 7), or run with the EwE engine; chosen cases to Ecospace as open-loop runs. A closed loop in Ecospace (restarting Ecospace every year) is too slow for a design.

## Install

Rpath (NOAA) is on GitHub, not on CRAN:

```r
install.packages("remotes")
remotes::install_github("NOAA-EDAB/Rpath")
```

It needs a C++ compiler (Rtools on Windows, the Xcode command line tools on macOS).

## Checks

`tests/testthat/test-mse.R`, on EwE's Anchovy Bay example:

- Rpath's Ecopath biomass equals EwE's within 1e-4 (also Benthos, estimated from EE);
- all 29 EwE vulnerabilities reach their predator-prey links (the file's IDs are the groups' sequence numbers);
- the loop with no error, full compliance and no inertia reproduces a plain Rpath run exactly;
- `tests/testthat/test-mse-ewe.R`: the effort path is written into the model copy and nothing else changes; the restart loop gives the same replicate as the stepwise loop; with Docker, EwE uses the written effort, Rpath and EwE agree under the same effort path (within 5%), and restarting EwE repeats the earlier years;
- less compliance gives less biomass, inertia steadier catch, and a closure rule with inertia never closes the fishery.

Rpath and EwE's own Ecosim can differ in details (integration steps; forcing functions or other settings of the Ecosim scenario that Rpath does not read): compare them in tab 1 and tab 7 before reporting results.

## Limits

- The rule sets effort of the stock's fleets, so it changes their catch of every group they fish.
- Compliance and inertia cannot be estimated from the model: they are scenarios, best anchored in data (unreported catch, the F history against reference points, fishing days against the plan).
- No spatial closed loop: chosen cases go to Ecospace (EwERunner) as open-loop runs.
- Results are only as good as the calibrated model: fit Ecosim first (EwE, EwERunner, DiagnosEwE).
