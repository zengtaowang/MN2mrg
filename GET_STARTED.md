<p align="center">
  <img src="docs/get_started/mn2mrg_logo.png" alt="MN2mrg logo" width="160">
</p>

# Getting Started with MN2mrg

**From a fitted Monolix or NONMEM model to a verified, simulation-ready mrgsolve environment, entirely in the browser.**

MN2mrg is a free, open-source R Shiny application that translates population PK/PD models from Monolix and NONMEM into [mrgsolve](https://mrgsolve.org) code, verifies the translation against the original software's predictions, and then lets you run the post-estimation work you usually need next: dosing simulations, sensitivity analysis, visual predictive checks (VPCs), and forest plots. No coding is required to use the app, and every result can be exported as YAML and R scripts so it can be reproduced outside the app.

This guide is a visual tour of what MN2mrg can do. For installation details and the programmatic API, see the [README](README.md).

> MN2mrg was presented at the 17th American Conference on Pharmacometrics (ACoP 2026), Oxon Hill, Maryland, poster **M-040**.

---

## Contents

1. [Why MN2mrg](#why-mn2mrg)
2. [Install and launch](#install-and-launch)
3. [How the workflow fits together](#how-the-workflow-fits-together)
4. [A tour of the app](#a-tour-of-the-app)
   - [Step 1: Translate your model](#step-1-translate-your-model)
   - [Step 2: Verify the translation](#step-2-verify-the-translation)
   - [Step 3: Simulate](#step-3-simulate)
   - [Step 4: Reproduce outside the app](#step-4-reproduce-outside-the-app)
5. [What the translator handles](#what-the-translator-handles)
6. [Using MN2mrg from R scripts](#using-mn2mrg-from-r-scripts)
7. [Citing MN2mrg](#citing-mn2mrg)

---

## Why MN2mrg

Monolix and NONMEM are the primary platforms for population PK/PD model estimation, but neither produces mrgsolve-compatible simulation code. In practice this means:

- **Manual re-coding is slow and error-prone.** Transcribing structural models, compartments, covariate relationships, and parameter estimates into mrgsolve takes hours per model.
- **There is no Monolix-to-mrgsolve translator.** Standalone NONMEM-to-mrgsolve tools exist, but nothing comparable has been available for Monolix, and none of them offer an interactive interface with integrated simulation.
- **Downstream plots are rebuilt ad hoc.** VPCs, dosing simulations, and forest plots tend to be written as one-off scripts on every project rather than standardized across a team.

MN2mrg addresses all three in a single browser-based tool, with built-in verification and traceability to support reproducibility and regulatory review.

---

## Install and launch

```r
# Install from GitHub
remotes::install_github("zengtaowang/MN2mrg")

# Launch the app
library(MN2mrg)
run_app()
```

`run_app()` forwards its arguments to `shiny::runApp()`, so for example `run_app(port = 8080, launch.browser = FALSE)` works as expected.

**Requirements**

- R (>= 4.4.0)
- `lixoftConnectors` is needed for **Monolix** translation only. It ships with MonolixSuite; see the [lixoftConnectors installation instructions](https://monolixsuite.slp-software.com/r-functions/2024R1/package-lixoftconnectors). The package installs, and the NONMEM paths run, without it.

---

## How the workflow fits together

<p align="center">
  <img src="docs/get_started/01_workflow.png" alt="MN2mrg workflow: Monolix project or NONMEM control stream is parsed, reviewed, and translated to mrgsolve code, verified against the source software, then used for dosing simulation, sensitivity analysis, VPC generation, and forest plots" width="520">
</p>

1. **Input:** a fitted Monolix project (`.mlxtran`) or a NONMEM control stream (`.ctl` / `.mod`) with its estimates.
2. **Parse, review and customize, generate:** MN2mrg reads the model and estimates, lets you review them, and writes equivalent mrgsolve code (`.cpp`).
3. **Verify:** the translated model's PRED/IPRED are compared against the predictions from Monolix or NONMEM.
4. **Simulate:** the verified model feeds directly into the dosing simulation, sensitivity analysis, VPC, and forest plot modules.

---

## A tour of the app

The app is organized into two sections in the sidebar: **Model Translation** and **mrgsolve Simulation**. The **Instructions** page summarizes what each module does.

<p align="center">
  <img src="docs/get_started/02_app_interface.png" alt="MN2mrg landing page and sidebar navigation" width="900">
</p>

| Sidebar section | Module | What you do there |
| --- | --- | --- |
| Model Translation | NONMEM to mrgsolve | Upload a control stream (`.ctl`, `.mod`); MN2mrg parses `$PRED`, `$PK`, `$DES`, and `$ERROR`, extracts estimates from the `.ext` file, and generates mrgsolve code |
| Model Translation | Monolix to mrgsolve | Load a Monolix `.mlxtran` project, review population parameters, omegas, beta (covariate) coefficients, and correlations, then preview and save the translated `.cpp` |
| mrgsolve Simulation | Dosing Simulation | Explore alternative dosing regimens with the translated model |
| mrgsolve Simulation | Sensitivity Analysis | See how predictions change as selected parameters vary |
| mrgsolve Simulation | VPC Generation | Configure, simulate, and plot visual predictive checks |
| mrgsolve Simulation | Forest Plot | Quantify covariate effects on exposure across scenarios |

### Step 1: Translate your model

Both platforms are supported. Below are two examples from the poster: a warfarin PK/PD model from the Monolix demo projects (model file plus SAEM estimates) and a NONMEM two-compartment PK model with covariates, each auto-translated into equivalent mrgsolve code.

**Monolix → mrgsolve**

<p align="center">
  <img src="docs/get_started/03_monolix_translation.png" alt="Monolix warfarin model file and SAEM parameter estimates alongside the translated mrgsolve code" width="800">
</p>

**NONMEM → mrgsolve**

<p align="center">
  <img src="docs/get_started/04_nonmem_translation.png" alt="NONMEM ADVAN4 TRANS4 control stream alongside the translated mrgsolve code with $PKMODEL, $PARAM, $OMEGA, $SIGMA, $PK, $ERROR, and $CAPTURE blocks" width="900">
</p>

In the NONMEM example, `ADVAN4 TRANS4` becomes an mrgsolve `$PKMODEL` with a depot compartment, the `THETA`s become `$PARAM` entries, the `OMEGA` and `SIGMA` blocks carry over with their estimates, and `IPRED` and `Y` are exposed through `$CAPTURE` so they are available in simulation output.

### Step 2: Verify the translation

Before simulating, check that the mrgsolve model reproduces the original fit. MN2mrg simulates PRED and IPRED with the translated model on the analysis dataset (applying the same filtering you used in Monolix or in the NONMEM `IGNORE` line) and plots them against the values from Monolix or NONMEM. Points on the line of identity mean the translation is faithful.

<p align="center">
  <img src="docs/get_started/05_verification.png" alt="Verification plot: Monolix PRED and IPRED versus mrgsolve PRED and IPRED for the Monolix demo model, falling on the line of identity" width="560">
</p>

### Step 3: Simulate

Once verified, the model is available to every simulation module.

**Visual predictive checks.** Choose the VPC type, axis variables, binning, and prediction intervals, then simulate in-session on the machine running the app (no job scheduler required). Multi-endpoint models are supported through DVID selection; the example shows the output for DVID 2.

<p align="center">
  <img src="docs/get_started/06_vpc.png" alt="VPC module: plot configuration setup and example VPC output for DVID 2" width="900">
</p>

**Sensitivity analysis.** Pick a parameter and a variation range, and MN2mrg overlays the resulting profiles so you can see which parameters drive the response. The example varies ka.

<p align="center">
  <img src="docs/get_started/08_sensitivity.png" alt="Sensitivity analysis module: parameter and variation-range selection with example output for ka" width="560">
</p>

**Forest plots.** Define a dosing regimen and covariate scenarios, and MN2mrg produces a forest plot of exposure (e.g., AUC) ratios relative to a reference scenario, with medians and 90% intervals.

<p align="center">
  <img src="docs/get_started/09_forest_plot.png" alt="Forest plot module: dosing regimen and covariate-scenario setup with example forest plot output" width="900">
</p>

**Dosing simulation.** Explore alternative regimens with the translated model directly from the Dosing Simulation page.

### Step 4: Reproduce outside the app

Every VPC and forest plot can be exported. Use **Download YAML Config** to save the plot configuration and **Download R Script** to save a script that regenerates the same output without the app. The **Reproducibility Bundle** download packages the two as a single `.zip` (`vpc_config.yaml` and `vpc_script.R` for a VPC), which is the recommended option for submission archives. The script calls `library(MN2mrg)` and needs no other helper files, so the package and, for a Monolix model, a MonolixSuite installation are all you need to rerun it.

<p align="center">
  <img src="docs/get_started/07_reproducibility_bundle.png" alt="The YAML configuration and the R script of a downloaded VPC bundle for the Monolix warfarin demo; paths are shown as placeholders" width="680">
</p>

The figure shows the start of each file for the warfarin demo, with the machine-specific paths replaced by `path/to/...`. The YAML records the paths of the dataset, the translated model, the Monolix project and the MonolixSuite installation, so edit them if you move the bundle to another machine. The [scripted walkthrough](#reproducing-an-in-app-result) below shows how to rerun a bundle.

---

## What the translator handles

| Feature | What it handles |
| --- | --- |
| Monolix library models | Translation of most Monolix library PK/PD models to mrgsolve (e.g., `oral1_1cpt_kaVCl.txt`) |
| NONMEM subroutines | Translation of most NONMEM subroutines to mrgsolve (e.g., ADVAN 1, 2, 3, 4) |
| Auto covariate detection | Recognizes continuous and categorical covariates defined in Monolix and applies their transformations (e.g., `logWT = log(WT/70)`) |
| Alphanumeric DVIDs | Monolix accepts alphanumeric DVID columns; MN2mrg converts them to numeric values compatible with mrgsolve |
| Inter-occasion variability (IOV) | Parses IOV defined in Monolix through the occasion column and GUI setup into the mrgsolve `$OMEGA` section |
| IPRED/PRED verification | Compares mrgsolve-simulated IPRED/PRED against Monolix or NONMEM output |
| Auto dataset filtration | Applies filtering conditions (Monolix GUI or NONMEM `IGNORE`) when generating verification and VPC plots |
| Downloadable YAML/R scripts | Exports YAML configuration and R scripts to reproduce in-app VPCs and forest plots outside the app |

---

## Using MN2mrg from R scripts

Every button in the app is a thin wrapper around an exported package function, so the same workflow can be scripted, embedded in a Quarto report, or run in batch. This walkthrough runs the Monolix route end to end on Monolix's own warfarin PK/PD demo (`demos/4.joint_models/4.1.continuous_PKPD`). The copy of the demo used here has a dataset filter, `removeLines: time>=100`, set in Monolix, and you will see MN2mrg pick it up on its own. Without a filter the verification message reads `Filters (auto): none detected` and the row counts below differ.

You need R with MN2mrg installed (see [Install and launch](#install-and-launch)), a MonolixSuite installation, and a Monolix project that has been run, so that its result folder (the folder next to the `.mlxtran` file) exists.

```r
library(MN2mrg)

project <- "path/to/warfarin_PKPDturnover_project.mlxtran"
monolix <- "path/to/MonolixSuite2024R1"
```

### 1. Translate the project

```r
tr <- monolix2mrgsolve(project, monolix)
writeLines(tr$code, "warfarin.cpp")
```

`tr$code` is the mrgsolve model. `tr$components` holds the pieces the later steps reuse, such as the observation-model map and the inter-occasion variability set-up. `cat(tr$code, sep = "\n")` prints the model; for the warfarin demo it is:

```cpp
$PROB
Autotranslated from monolix: path/to/warfarin_PKPDturnover_project.mlxtran
Wafarrin PKPD model.

$PARAM @annotated
ka_pop       : 0.543557   : ka population parameter
V_pop        : 7.57748    : V population parameter
Cl_pop       : 0.140164   : Cl population parameter
R0_pop       : 97.0772    : R0 population parameter
kout_pop     : 0.0504431  : kout population parameter
Imax_pop     : 0.999956   : Imax population parameter
IC50_pop     : 1.05571    : IC50 population parameter
beta_V_lw70  : 0.885984   : V_lw70 covariate effect
beta_Cl_lw70 : 0.582565   : Cl_lw70 covariate effect
wt           : 1          : wt as covariate
age          : 1          : age as covariate
sex          : 0          : sex as covariate
DVID         : 1          : Observation ID

$OMEGA @annotated
omega_ka       : 0.612354   : IIV on ka
omega_V        : 0.0213271  : IIV on V
omega_Cl       : 0.0712882  : IIV on Cl
omega_R0       : 3.80641e-05 : IIV on R0
omega_kout     : 0.012212   : IIV on kout
omega_Imax     : 3.3582     : IIV on Imax
omega_IC50     : 0.154192   : IIV on IC50

$SIGMA @annotated
a1           : 0.638789   : ADD ERROR for DVID 1
b1           : 0.00175263 : PROP ERROR for DVID 1
a2           : 9.38442    : ADD ERROR for DVID 2

$CMT
Ad
Ac
R

$MAIN
double lw70 = log(wt/70.0);
double ka = exp(log(ka_pop) + omega_ka);
double V = exp(log(V_pop) + beta_V_lw70*lw70 + omega_V);
double Cl = exp(log(Cl_pop) + beta_Cl_lw70*lw70 + omega_Cl);
double R0 = exp(log(R0_pop) + omega_R0);
double kout = exp(log(kout_pop) + omega_kout);
double odds_Imax = exp(log( Imax_pop / ( 1 - Imax_pop ) ) + omega_Imax);
double Imax = odds_Imax / (1.0 + odds_Imax);
double IC50 = exp(log(IC50_pop) + omega_IC50);
double R_0 = R0;
double kin = R0 * kout;

$ODE
double Cc = Ac/V;

// Differential equations
dxdt_Ad = -ka * Ad;
dxdt_Ac = ka * Ad - (Cl/V) * Ac;
dxdt_R = kin * (1 - Imax * Cc/(Cc+IC50)) - kout * R;

$TABLE
double y1_ = Cc + (a1 + b1*Cc);
double y2_ = R + a2;

double Y = y1_;  // Default (DVID=1)
if(DVID==2){
  Y = y2_;
}

$CAPTURE Y Cc
```

A few things to notice:

- The population values in `$PARAM` and the variances in `$OMEGA` and `$SIGMA` are the final estimates read from the project's result folder. A covariate effect such as `beta_V_lw70` and the transformation `lw70 = log(wt/70.0)` come from the covariate set-up in Monolix.
- Covariates (`wt`, `age`, `sex`) are parameters with default values, so you can change them when you simulate a different subject.
- Both observation models are in `$TABLE`: `DVID` selects `y1_` (the PK concentration) or `y2_` (the PD response) as the output `Y`.
- The `$PROB` text records the project the model came from (the real file path appears on that line; it is shortened here).

### 2. Verify the translation

`verify_monolix_translation()` simulates the translated model with the estimates Monolix wrote to its result folder and compares it with Monolix's own `popPred` and `indivPred_mode`:

```r
ver <- verify_monolix_translation(tr$code, project, monolix, components = tr$components)
cat(ver$message)
#> Verification complete
#> Filters (auto): removeLines: time>=100

ver$plot                       # one row of PRED and IPRED panels per observation model
head(ver$data$y1)              # Monolix's predictions next to the mrgsolve values (MRGPRED, MRGIPRED)
```

<p align="center">
  <img src="docs/get_started/10_script_verification.png" alt="Verification plots from a script: mrgsolve PRED and IPRED against Monolix popPred and indivPred_mode for the two observation models of the warfarin demo, all on the identity line" width="520">
</p>

The second line of the message is the filter MN2mrg read from the project. Monolix did not use the rows at time 100 or later, so neither does the verification or the VPC: the raw data file has 511 rows and the prepared dataset below has 438.

### 3. Prepare the dataset

`monolix_dataset_opts()` loads the project and returns everything the data preparation needs (the column roles, the filter, the observation-model map). `prep_vpc_dataset()` then applies them to the raw data:

```r
opts <- monolix_dataset_opts(project, monolix)
raw  <- data.table::fread(opts$data_info$dataFile, na.strings = ".")
prep <- prep_vpc_dataset(raw, column_map = list(), mode = "monolix", opts = opts)
nrow(prep$data)
#> [1] 438
```

`column_map` stays empty for Monolix: the roles of the columns come from the project.

### 4. Simulate

```r
sim <- run_vpc_sim(
  mod_path      = "warfarin.cpp",
  data          = prep$data,
  n_rep         = 100,
  carry_list    = c("EVID", "DVID", "ROW"),
  parallel_mode = "local",
  seed          = 1234
)
```

The result holds `sim$obs_df` (the observations) and `sim$sim_df` (the replicates). `carry_list` names the columns copied into the simulation output; to split a VPC by a covariate later, add its name here (for example `c("EVID", "DVID", "ROW", "sex")`).

### 5. Render the VPC

`render_vpc_plot()` takes the observations, the simulation and a list of plot settings. Anything you leave out gets a default, so the list only needs what you want to change:

```r
settings <- list(
  dvid    = 2,                  # which observation model to plot (y1 = 1, y2 = 2)
  title   = "Warfarin PD",
  x_label = "Time (h)",
  y_label = "PCA",
  bins    = "pretty"            # how the time axis is binned
)

p <- render_vpc_plot(sim$obs_df, sim$sim_df, settings,
                     cat_covariate_all_categories = prep$cat_covariate_all_categories)
ggplot2::ggsave("vpc.png", p, width = 7, height = 5, dpi = 150)
```

<p align="center">
  <img src="docs/get_started/11_script_vpc.png" alt="Visual predictive check of the warfarin PD observation model produced from a script" width="560">
</p>

Other settings go in the same list, for example `lloq = 0.5` (adds a panel with the probability of being below the limit), `logY = TRUE`, `predCorr = TRUE`, `xlim = c(0, 96)`, `ylim = c(0, NA)`, `obsdv = FALSE` to hide the observed points, `pici = FALSE` to hide the observed percentile lines, and `stratify` to split the plot by a covariate carried in step 4, for example `stratify = list(sex = list(type = "categorical"))` or `stratify = list(wt = list(type = "continuous", method = "median"))`. The settings the app writes under `plots:` in its YAML file are these same entries, which is how a downloaded bundle reproduces an in-app plot.

### Reproducing an in-app result

The app's **Download Reproducibility Bundle** writes the same steps as a script, `vpc_script.R`, plus `vpc_config.yaml` with the settings you chose. To rerun it:

```sh
Rscript vpc_script.R
```

from the folder that holds the two files. The plots are written to the `vpc_output` folder. The YAML records the paths of the project, the model and the MonolixSuite installation, so edit them if you move the bundle to another machine.

---

## Citing MN2mrg

If MN2mrg helps your work, please cite:

> Wang Z, Heathman MA, Kim SJ, Miles S, Vélez de Mendizábal N. *MN2mrg: An Open-Source R Shiny Application for Automated Translation of Monolix and NONMEM Models to mrgsolve for Simulation Workflows.* Poster M-040, 17th American Conference on Pharmacometrics (ACoP), Oxon Hill, Maryland, October 11–14, 2026.

Questions, bugs, and feature requests are welcome on the [issue tracker](https://github.com/zengtaowang/MN2mrg/issues).
