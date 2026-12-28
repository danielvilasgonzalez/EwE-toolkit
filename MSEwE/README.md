# MSEwE

<img src="../WMed-EwEbuilder/images/msewe_logo.png" alt="MSEwE" height="80">

Part of the [EwE-toolkit](../README.md). Closed-loop management strategy evaluation (MSE) of EwE models.
Start it from R with the repository folder as the working directory: `shiny::runApp("MSEwE")`, or from the suite home page.
Functions: `MSEwE/lib_mse.R`.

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

- **1 Model**: the EwE model (.eiixml) and its Ecosim scenario; Rpath balances it again; compare with EwE's Ecopath biomass.
- **2 Operating models**: versions of the model with scaled vulnerabilities (v' = 1 + (v - 1) x scale), years, recruitment variability; B0 and Fmsy of each version, from its own equilibrium runs.
- **3 Management**: stock (several groups for stanzas), fleets, rules, assessment error, Blim.
- **4 Governance**: compliance and inertia values, compliance by fleet; size of the design.
- **5 Run**: the design runs in the background; designs are kept in `<out_dir>/mse_runs/`.
- **6 Results**: governance grid per measure, trajectories of one cell, performance table.
- **7 To Ecospace**: the median effort of a cell by year, for runs in EwERunner (which takes one multiplier per fleet per run: the mean; the yearly csv for when the runner takes yearly effort).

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
- less compliance gives less biomass, inertia steadier catch, and a closure rule with inertia never closes the fishery.

Rpath and EwE's own Ecosim can differ in details; compare a run of the same effort in both (EwERunner) before reporting results.

## Limits

- The rule sets effort of the stock's fleets, so it changes their catch of every group they fish.
- Compliance and inertia cannot be estimated from the model: they are scenarios, best anchored in data (unreported catch, the F history against reference points, fishing days against the plan).
- No spatial closed loop: chosen cases go to Ecospace (EwERunner) as open-loop runs.
- Results are only as good as the calibrated model: fit Ecosim first (EwE, EwERunner, DiagnosEwE).
