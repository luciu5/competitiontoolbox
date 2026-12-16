## competitiontoolbox 0.7.5

Please restore competitiontoolbox to CRAN. Version 0.7.4 was archived on
2026-09-17 after the model registry test failed on r-oldrel-macos-arm64.
The archived report also flagged ATLAS, MKL and noLD.

The Cournot calibration could pass a non-finite objective to L-BFGS-B.
This release requires antitrust >= 0.99.36, which rescales the optimization
and avoids singular parameter values. It also requires trade >= 0.8.7
for unlimited quotas. Both versions are available from CRAN.

The tests run all 34 model configurations, check Cournot prices and
quantities, and execute generated R examples for horizontal and vertical
mergers, tariffs and quotas. The package has no standalone vignette.

## Checks on 2026-12-16

R-hub ran R CMD check --as-cran --no-manual with antitrust 0.99.36
and trade 0.8.7 from CRAN. All 366 expectations passed on each of
the following systems.

- Linux R-devel r91103 with online incoming checks enabled. The only
  NOTE identified this as a new submission of an archived package.
- R-devel with ATLAS, Intel MKL and no long double. All three checks
  returned OK.
- Windows R 4.6.2 returned OK.
- macOS ARM64 with R 4.5.3 (oldrel) returned OK.

R 4.6.2 on Ubuntu 22.04, x86_64. R CMD check --as-cran on the submission
archive passed all 366 expectations and the PDF and HTML manual checks.
There were no errors or warnings. Remote incoming checks were disabled
locally because DNS was unavailable. The sole NOTE concerned system clock
verification.

## Source archive SHA-256

`b4f41028b5a96e0f743698cb67b9591d175ba3a56f64bb3dd69c37436af842e8`
