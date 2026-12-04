# Using MN2mrg from R scripts

Part of [Getting Started with MN2mrg](../GET_STARTED.md). To do the same in the app, see [Using the MN2mrg app](guide_app.md).

Every button in the app is a thin wrapper around an exported package function, so the same workflow can be scripted, embedded in a Quarto report, or run in batch. This walkthrough runs the Monolix route end to end on Monolix's own warfarin PK/PD demo (`demos/4.joint_models/4.1.continuous_PKPD`). The copy of the demo used here has a dataset filter, `removeLines: time>=100`, set in Monolix, and you will see MN2mrg pick it up on its own. Without a filter the verification message reads `Filters (auto): none detected` and the row counts below differ.

You need R with MN2mrg installed (see [Install and launch](../GET_STARTED.md#install-and-launch)), a MonolixSuite installation, and a Monolix project that has been run, so that its result folder (the folder next to the `.mlxtran` file) exists.

```r
library(MN2mrg)

project <- "path/to/warfarin_PKPDturnover_project.mlxtran"
monolix <- "path/to/MonolixSuite2024R1"
```

## 1. Translate the project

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

## 2. Verify the translation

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
  <img src="get_started/10_script_verification.png" alt="Verification plots from a script: mrgsolve PRED and IPRED against Monolix popPred and indivPred_mode for the two observation models of the warfarin demo, all on the identity line" width="520">
</p>

The second line of the message is the filter MN2mrg read from the project. Monolix did not use the rows at time 100 or later, so neither does the verification or the VPC: the raw data file has 511 rows and the prepared dataset below has 438.

## 3. Prepare the dataset

`monolix_dataset_opts()` loads the project and returns everything the data preparation needs (the column roles, the filter, the observation-model map). `prep_vpc_dataset()` then applies them to the raw data:

```r
opts <- monolix_dataset_opts(project, monolix)
raw  <- data.table::fread(opts$data_info$dataFile, na.strings = ".")
prep <- prep_vpc_dataset(raw, column_map = list(), mode = "monolix", opts = opts)
nrow(prep$data)
#> [1] 438
```

`column_map` stays empty for Monolix: the roles of the columns come from the project.

## 4. Simulate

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

## 5. Render the VPC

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
  <img src="get_started/11_script_vpc.png" alt="Visual predictive check of the warfarin PD observation model produced from a script" width="560">
</p>

Other settings go in the same list, for example `lloq = 0.5` (adds a panel with the probability of being below the limit), `logY = TRUE`, `predCorr = TRUE`, `xlim = c(0, 96)`, `ylim = c(0, NA)`, `obsdv = FALSE` to hide the observed points, `pici = FALSE` to hide the observed percentile lines, and `stratify` to split the plot by a covariate carried in step 4, for example `stratify = list(sex = list(type = "categorical"))` or `stratify = list(wt = list(type = "continuous", method = "median"))`. The settings the app writes under `plots:` in its YAML file are these same entries, which is how a downloaded bundle reproduces an in-app plot.

## Reproducing an in-app result

The app's **Download Reproducibility Bundle** writes the same steps as a script, `vpc_script.R`, plus `vpc_config.yaml` with the settings you chose. To rerun it:

```sh
Rscript vpc_script.R
```

from the folder that holds the two files. The plots are written to the `vpc_output` folder. The YAML records the paths of the project, the model and the MonolixSuite installation, so edit them if you move the bundle to another machine.
