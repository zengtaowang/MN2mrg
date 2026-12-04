# Using the MN2mrg app

Part of [Getting Started with MN2mrg](../GET_STARTED.md). This guide walks through the app. To do the same from R code, see [Using MN2mrg from R scripts](guide_scripts.md). Installation and launching are described in [Install and launch](../GET_STARTED.md#install-and-launch).

The app is organized into two sections in the sidebar: **Model Translation** and **mrgsolve Simulation**. The **Instructions** page summarizes what each module does.

<p align="center">
  <img src="get_started/02_app_interface.png" alt="MN2mrg landing page and sidebar navigation" width="900">
</p>

| Sidebar section | Module | What you do there |
| --- | --- | --- |
| Model Translation | NONMEM to mrgsolve | Upload a control stream (`.ctl`, `.mod`); MN2mrg parses `$PRED`, `$PK`, `$DES`, and `$ERROR`, extracts estimates from the `.ext` file, and generates mrgsolve code |
| Model Translation | Monolix to mrgsolve | Load a Monolix `.mlxtran` project, review population parameters, omegas, beta (covariate) coefficients, and correlations, then preview and save the translated `.cpp` |
| mrgsolve Simulation | Dosing Simulation | Explore alternative dosing regimens with the translated model |
| mrgsolve Simulation | Sensitivity Analysis | See how predictions change as selected parameters vary |
| mrgsolve Simulation | VPC Generation | Configure, simulate, and plot visual predictive checks |
| mrgsolve Simulation | Forest Plot | Quantify covariate effects on exposure across scenarios |

## Step 1: Translate your model

Both platforms are supported. Below are two examples from the poster: a warfarin PK/PD model from the Monolix demo projects (model file plus SAEM estimates) and a NONMEM two-compartment PK model with covariates, each auto-translated into equivalent mrgsolve code.

**Monolix → mrgsolve**

<p align="center">
  <img src="get_started/03_monolix_translation.png" alt="Monolix warfarin model file and SAEM parameter estimates alongside the translated mrgsolve code" width="800">
</p>

**NONMEM → mrgsolve**

<p align="center">
  <img src="get_started/04_nonmem_translation.png" alt="NONMEM ADVAN4 TRANS4 control stream alongside the translated mrgsolve code with $PKMODEL, $PARAM, $OMEGA, $SIGMA, $PK, $ERROR, and $CAPTURE blocks" width="900">
</p>

In the NONMEM example, `ADVAN4 TRANS4` becomes an mrgsolve `$PKMODEL` with a depot compartment, the `THETA`s become `$PARAM` entries, the `OMEGA` and `SIGMA` blocks carry over with their estimates, and `IPRED` and `Y` are exposed through `$CAPTURE` so they are available in simulation output.

## Step 2: Verify the translation

Before simulating, check that the mrgsolve model reproduces the original fit. MN2mrg simulates PRED and IPRED with the translated model on the analysis dataset (applying the same filtering you used in Monolix or in the NONMEM `IGNORE` line) and plots them against the values from Monolix or NONMEM. Points on the line of identity mean the translation is faithful.

<p align="center">
  <img src="get_started/05_verification.png" alt="Verification plot: Monolix PRED and IPRED versus mrgsolve PRED and IPRED for the Monolix demo model, falling on the line of identity" width="560">
</p>

## Step 3: Simulate

Once verified, the model is available to every simulation module.

**Visual predictive checks.** Choose the VPC type, axis variables, binning, and prediction intervals, then simulate in the R session that runs the app, so no cluster or job scheduler is needed (parallel simulation on your own SGE cluster is off by default; see the README). Multi-endpoint models are supported through DVID selection; the example shows the output for DVID 2.

<p align="center">
  <img src="get_started/06_vpc.png" alt="VPC module: plot configuration setup and example VPC output for DVID 2" width="900">
</p>

**Sensitivity analysis.** Pick a parameter and a variation range, and MN2mrg overlays the resulting profiles so you can see which parameters drive the response. The example varies ka.

<p align="center">
  <img src="get_started/08_sensitivity.png" alt="Sensitivity analysis module: parameter and variation-range selection with example output for ka" width="560">
</p>

**Forest plots.** Define a dosing regimen and covariate scenarios, and MN2mrg produces a forest plot of exposure (e.g., AUC) ratios relative to a reference scenario, with medians and 90% intervals.

<p align="center">
  <img src="get_started/09_forest_plot.png" alt="Forest plot module: dosing regimen and covariate-scenario setup with example forest plot output" width="900">
</p>

**Dosing simulation.** Explore alternative regimens with the translated model directly from the Dosing Simulation page.

## Step 4: Reproduce outside the app

Every VPC and forest plot can be exported. Use **Download YAML Config** to save the plot configuration and **Download R Script** to save a script that regenerates the same output without the app. The **Reproducibility Bundle** download packages the two as a single `.zip` (`vpc_config.yaml` and `vpc_script.R` for a VPC), which is the recommended option for submission archives. The script calls `library(MN2mrg)` and needs no other helper files, so the package and, for a Monolix model, a MonolixSuite installation are all you need to rerun it.

<p align="center">
  <img src="get_started/07_reproducibility_bundle.png" alt="The YAML configuration and the R script of a downloaded VPC bundle for the Monolix warfarin demo; paths are shown as placeholders" width="680">
</p>

The figure shows the start of each file for the warfarin demo, with the machine-specific paths replaced by `path/to/...`. The YAML records the paths of the dataset, the translated model, the Monolix project and the MonolixSuite installation, so edit them if you move the bundle to another machine. The [scripted walkthrough](guide_scripts.md#reproducing-an-in-app-result) shows how to rerun a bundle.
