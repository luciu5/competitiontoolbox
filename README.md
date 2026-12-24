# competitiontoolbox

How would a merger, tariff, or import quota change prices in your market?
`competitiontoolbox` gives researchers and practitioners an interactive Shiny
interface to enter market data and explore merger and trade-policy
counterfactuals without writing R code.

The app offers 34 configurations covering horizontal mergers (14), vertical
mergers (2), tariffs (16), and quotas (2). The
[hosted app](https://daag.shinyapps.io/ct_shiny/) and the CRAN release can
differ from this development branch.

[Release notes](NEWS.md) · [Report a bug](https://github.com/oligopod/competitiontoolbox/issues/new?template=bug_report.yml)

## Features

The app allows users to

* simulate horizontal mergers with `antitrust`, vertical mergers with `vertical`, and tariffs and quotas with `trade` under various competitive environments and market demand forms
* input specific market characteristics such as product prices, margins, output, and assumed market elasticity
* optionally combine the merging firms’ offerings into one product for a horizontal Logit Bertrand merger
* browse stored merger results and precomputed tariff distributions under **Numerical Simulations** → **Tariffs**
* select **Save for comparison** below the equilibrium checks, then open **Compare** to review runs from this session or choose **Download CSV**
* copy auto-generated R code that runs the inputted simulation

Use R directly for analyses with `coordination`, `financial` or `antitrustBayes`. These packages are outside the app.

Read the [horizontal merger workflow](https://oligopod.github.io/antitrust/articles/Workflow.html),
[linked supply-chain guide](https://oligopod.github.io/vertical/articles/linked-supply-chain-merger.html)
or [trade reference](https://oligopod.github.io/trade/articles/Reference.html)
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

## Contributors

For dependency-stack release certification, local server and R-code checks,
and manual browser acceptance, see
[application and release verification](.ci/READINESS.md).
