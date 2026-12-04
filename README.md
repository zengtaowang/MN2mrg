# MN2mrg

An R package with a Shiny front end for translating population
pharmacokinetic and pharmacodynamic (PK/PD) models from Monolix and
NONMEM into [mrgsolve](https://mrgsolve.org), and for running the
downstream work a pharmacometrician typically needs after estimation.

**New here?** Start with [Getting Started](GET_STARTED.md). It links to a
step-by-step guide for the app, with screenshots
([Using the MN2mrg app](docs/guide_app.md)), and one for R code
([Using MN2mrg from R scripts](docs/guide_scripts.md)).

## Why

Manual translation of Monolix or NONMEM population models to mrgsolve
is time-consuming, error-prone, and repetitive across projects.
MN2mrg automates the translation and integrates it with the
post-estimation workflow:

* Verification of the translation against the PRED and IPRED that
  Monolix or NONMEM wrote
* Dosing regimen exploration
* Sensitivity analysis
* Visual predictive checks (VPC), simulated in the R session that runs
  the app, so no cluster or job scheduler is needed. Running the
  simulation in parallel as an SGE array job through clustermq is off by
  default; a deployment with its own cluster can enable it (see below).
* Forest plots for covariate effects
* Reproducibility bundles (download a `.zip` that regenerates the VPC
  off-app for submission archives; the script needs MN2mrg installed)

## Status

Version 0.1.0, in active development. The API may still change
between versions.

## Installation

```r
# From GitHub. Add ref = "<tag>" to pin a release instead of the
# default branch.
remotes::install_github("zengtaowang/MN2mrg")

# Or from a local clone:
devtools::install()
```

R (>= 4.4.0) is required.

Translating a **Monolix** project also needs the `lixoftConnectors` R
package, which ships with MonolixSuite, and a MonolixSuite installation.
See the [lixoftConnectors installation instructions](https://monolixsuite.slp-software.com/r-functions/2024R1/package-lixoftconnectors).
NONMEM translation does not need either.

## Launching the Shiny app

```r
library(MN2mrg)
run_app()
```

`run_app()` forwards its arguments to `shiny::runApp()`, so
`run_app(port = 8080, launch.browser = FALSE)` works as expected.

To pre-fill the "MonolixSuite Path" box on the Monolix tab, for example in a
shared deployment, set the `MN2MRG_MONOLIX_PATH` environment variable before
the app starts, such as
`Sys.setenv(MN2MRG_MONOLIX_PATH = "/path/to/MonolixSuite2024R1")`.

To let VPC simulations run in parallel on your own SGE cluster, set
`MN2MRG_VPC_HPC=true` before the app starts and install `clustermq`. The
shipped `inst/extdata/sge.tmpl` is a generic starting point; point
`MN2MRG_SGE_TEMPLATE` at a template written for your cluster. The compute
nodes must be able to read the model and write the worker logs.

## Programmatic use

Most of the workflow is available as package functions, for scripts, batch
jobs or Quarto reports. The Dosing Simulation and Sensitivity Analysis tabs
are app-only and have no package function.
[Using MN2mrg from R scripts](docs/guide_scripts.md) walks through the
Monolix route with runnable code.

| Task | Functions |
| --- | --- |
| Translate a model | `nonmem2mrgsolve()`, `monolix2mrgsolve()` |
| Verify the translation | `verify_nonmem_translation()`, `verify_monolix_translation()` |
| Read and prepare a dataset | `read_nonmem_data()`, `monolix_dataset_opts()`, `prep_vpc_dataset()` |
| Simulate and plot a VPC | `run_vpc_sim()`, `render_vpc_plot()`, `vpc_spec_from_yaml()` |
| Launch the app | `run_app()` |

The other exported functions (`set_option()`, `read_ext()`, `init_quarto()`,
`plot_quarto()`, `render_quarto()`) support the scripts that the app
downloads. Each function has a help page, for example `?verify_monolix_translation`.

### Translate a NONMEM model

```r
library(MN2mrg)

res <- nonmem2mrgsolve("path/to/run.mod")   # finds run.ext next to the .mod
writeLines(res$code, "run.cpp")
cat(res$message, sep = "\n")                 # warnings, e.g. PHI() passed through
```

Models that use the M3 method (`PHI()`) are translated with `PHI()` left
in place, so the BQL branch needs a manual edit before the `.cpp`
compiles. `res$message` says when this applies.

### Translate a Monolix project

```r
res <- monolix2mrgsolve(
  project_path = "path/to/run.mlxtran",
  monolix_path = "/path/to/MonolixSuite2024R1"
)
writeLines(res$code, "run.cpp")
```

This needs a MonolixSuite installation (see Installation). Covariate and
regressor values written into `$PARAM` default to 1 (continuous) and 0
(categorical); pass `cont_covariate_values`, `cat_covariate_values` or
`regressor_values` to change them.

### Downloaded bundles

The VPC and forest-plot tabs can download a script that regenerates the
result outside the app. Both scripts call `library(MN2mrg)`, so the package
must be installed on the machine that runs them. The VPC script records
the MN2mrg version it was generated with in a comment next to that call.
A VPC bundle is `vpc_config.yaml` plus `vpc_script.R`; run it with
`Rscript vpc_script.R` from the folder that holds them.

## Development

* R (>= 4.4.0).
* `devtools::document()` regenerates `NAMESPACE` and `man/*.Rd` after
  any change under `R/`.
* Quality gate: `devtools::check()` should return zero errors.

## Repository layout

```
MN2mrg/
├── R/                          Exported package functions
├── inst/
│   ├── shiny/app.R              Shiny app source (run_app() launches this)
│   ├── templates/               forest_template.R, copied into the forest bundle
│   ├── www/                     Stylesheet for the app
│   └── extdata/
│       ├── monolix_library_models/  Monolix PK library structural models
│       └── sge.tmpl             SGE template, retained but unused (HPC off)
├── man/                        Roxygen-generated .Rd (do not hand-edit)
├── docs/                       Guides (app and scripts) and their figures
├── GET_STARTED.md              Introduction and links to the guides
├── DESCRIPTION                 Package metadata + dependencies
└── NAMESPACE                   Roxygen-generated exports/imports
```

## Authors

* Zengtao Wang, original author
* Samuel Miles, interim maintainer for the R package refactor
* Mike Heathman, NONMEM and VPC contributor
* Se Jin Kim, contributor
* Nieves Vélez de Mendizábal, sponsor
* Eli Lilly and Company, copyright holder

## License

Copyright 2026 Eli Lilly and Company.

Licensed under the Apache License, Version 2.0. You may not use this
file except in compliance with the License. You may obtain a copy of
the License at <http://www.apache.org/licenses/LICENSE-2.0>, or read the
full text in [`LICENSE`](LICENSE). Attribution notices are in
[`NOTICE`](NOTICE).

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or
implied. See the License for the specific language governing
permissions and limitations under the License.
