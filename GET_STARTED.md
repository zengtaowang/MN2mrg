<p align="center">
  <img src="docs/get_started/mn2mrg_logo.png" alt="MN2mrg logo" width="160">
</p>

# Getting Started with MN2mrg

**From a fitted Monolix or NONMEM model to a verified, simulation-ready mrgsolve environment, in the browser or from R scripts.**

MN2mrg is a free, open-source R Shiny application that translates population PK/PD models from Monolix and NONMEM into [mrgsolve](https://mrgsolve.org) code, verifies the translation against the original software's predictions, and then lets you run the post-estimation work you usually need next: dosing simulations, sensitivity analysis, visual predictive checks (VPCs), and forest plots. No coding is required to use the app, and every result can be exported as YAML and R scripts so it can be reproduced outside the app.

This page introduces MN2mrg and how to install it. Two guides then show the workflow step by step: one in the app, with screenshots, and one from R code. The [README](README.md) has the installation details and a short programmatic reference.

> MN2mrg was presented at the 17th American Conference on Pharmacometrics (ACoP 2026), Oxon Hill, Maryland, poster **M-040**.

---

## Contents

1. [Why MN2mrg](#why-mn2mrg)
2. [Install and launch](#install-and-launch)
3. [How the workflow fits together](#how-the-workflow-fits-together)
4. [What the translator handles](#what-the-translator-handles)
5. [The two guides](#the-two-guides)
6. [Citing MN2mrg](#citing-mn2mrg)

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

## The two guides

| Guide | Use it when | Covers |
| --- | --- | --- |
| [Using the MN2mrg app](docs/guide_app.md) | You prefer a browser interface | Translating a Monolix or NONMEM model, verifying it, running VPCs, sensitivity analysis, dosing simulations and forest plots, and downloading a reproducibility bundle |
| [Using MN2mrg from R scripts](docs/guide_scripts.md) | You want to script, batch or embed the workflow | The Monolix route end to end on a demo project: translate, verify, prepare the dataset, simulate, render a VPC, and rerun a downloaded bundle |

---

## Citing MN2mrg

If MN2mrg helps your work, please cite:

> Wang Z, Heathman MA, Kim SJ, Miles S, Vélez de Mendizábal N. *MN2mrg: An Open-Source R Shiny Application for Automated Translation of Monolix and NONMEM Models to mrgsolve for Simulation Workflows.* Poster M-040, 17th American Conference on Pharmacometrics (ACoP), Oxon Hill, Maryland, October 11–14, 2026.

Questions, bugs, and feature requests are welcome on the [issue tracker](https://github.com/zengtaowang/MN2mrg/issues).
