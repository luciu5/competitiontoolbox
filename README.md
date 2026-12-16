# competitiontoolbox

Use the Shiny application to simulate mergers, tariffs and quotas. Choose a model, edit its market inputs and copy the generated R code to reproduce a simulation.

```r
competitiontoolbox::ct_shiny()
```

## Installation

Use the legacy versions together in a fresh R library. To install this maintenance branch from GitHub, start a fresh R session and run

```r
install.packages("remotes")
remotes::install_github("luciu5/antitrust@legacy", upgrade = "never")
remotes::install_github("luciu5/trade@legacy", upgrade = "never")
remotes::install_github("luciu5/competitiontoolbox@legacy", upgrade = "never")
```

The [legacy branch](https://github.com/luciu5/competitiontoolbox/tree/legacy) maintains the original interface.
The [development branch](https://github.com/luciu5/competitiontoolbox/tree/master) contains the next generation of the package.

[Release notes](NEWS.md) · [Report a bug](https://github.com/luciu5/competitiontoolbox/issues)

Include a small reproducible example, the result you expected and the output of `sessionInfo()`.
