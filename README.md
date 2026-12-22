# competitiontoolbox

How would a merger, tariff, or import quota change prices in your market?
`competitiontoolbox` lets you enter market data and explore these
counterfactuals in a Shiny app without writing R code.

The app offers 34 configurations covering horizontal mergers (14), vertical
mergers (2), tariffs (16) and quotas (2). The
[hosted app](https://daag.shinyapps.io/ct_shiny/) and the CRAN release can
differ from this development branch.

[Release notes](NEWS.md) · [Report a bug](https://github.com/luciu5/competitiontoolbox/issues/new?template=bug_report.yml)

## Why `competitiontoolbox`?

`competitiontoolbox` provides researchers and practitioners with an easy-to-use interactive environment that introduces a variety of merger simulation models encountered in antitrust frameworks. The app provides a useful launching point for users interested in conducting their own merger simulation analyses.

## Features

The app allows users to

* simulate horizontal mergers with `antitrust`, vertical mergers with `vertical`, and tariffs and quotas with `trade` under various competitive environments and market demand forms
* input specific market characteristics such as product prices, margins, output, and assumed market elasticity
* browse stored horizontal and supply-chain simulation results and their distributions
* copy auto-generated R code that runs the inputted simulation

Read the [horizontal merger workflow](https://github.com/luciu5/antitrust/blob/master/vignettes/Workflow.Rmd),
[linked supply-chain guide](https://github.com/luciu5/vertical/blob/main/vignettes/linked-supply-chain-merger.Rmd)
or [trade reference](https://github.com/luciu5/trade/blob/master/vignettes/Reference.Rmd)
for model assumptions and inputs.

For more details concerning the numerical simulations included in the app, consult [Taragin and Loudermilk (2019)](https://doi.org/10.13140/RG.2.2.30872.85760/1) and [Sheu and Taragin (2021)](https://doi.org/10.1111/1756-2171.12385).

## Installation

In a fresh R session, install from [R-universe](https://oligopod.r-universe.dev/packages).

```r
install.packages("competitiontoolbox", repos = c(
  oligopod = "https://oligopod.r-universe.dev",
  CRAN = "https://cloud.r-project.org"
))
```

For GitHub development builds, use the [shared installer](https://github.com/oligopod/ioverse).
It builds guides with Pandoc by default. Set `build_vignettes = FALSE` to skip them.

```r
source("https://raw.githubusercontent.com/oligopod/ioverse/main/tools/install_ioverse.R")
install_ioverse("competitiontoolbox")
```

Use `install_ioverse()` for all seven packages. Restart R before updating loaded packages.

## Usage
```r
library(competitiontoolbox)
ct_shiny()
```
This will open the `competitiontoolbox` web interface and the user will be greeted by the **Introduction** tab. Users may proceed to the **Mergers**, **Trade**, **Numerical Simulations**, or **Other Resources** tabs. All tabs are self-contained and provide directions on how to proceed.

Click **Simulate** after editing the grid. Inspect **Messages** and
**Diagnostics**. The latter includes equilibrium checks for the baseline and
the simulated market. A skipped or unavailable check provides no verdict.
**R Code** captures the last successful run with `model_spec()`,
`calibrate_model()`, `counterfactual()` and `simulate()`. Copy the whole script
to replay it in a fresh R session.

Follow [From a merger question to reproducible R code](vignettes/gui-to-r-merger.Rmd) for a short walkthrough: verify inputs, inspect diagnostics, interpret a result, and save the copied **R Code** as a standalone script.

## Dependencies

See [DESCRIPTION](DESCRIPTION) for required packages and minimum versions.

## Contributor release certification

The dependency-stack workflow bootstraps from antitrust and trade `master` and
coordination and vertical `main`, and records the resolved commit for each
package. Select release certification and provide full 40-character SHAs for
antitrust, coordination, trade, and vertical to validate a fixed candidate
stack. It also checks `ci/release-dependencies.json` and the public Stackelberg
helpers required by trade.

See [application and release verification](.ci/READINESS.md) for local server
and standalone R-code checks, the required browser interactions, and the
distinction between a hosted CI waiver and a passing certification.
