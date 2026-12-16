## competitiontoolbox 0.7.5

This is a proposed return from the archive. Version 0.7.4 was archived
on 2026-09-17 after the model registry test failed on r-oldrel-macos-arm64.
The Cournot calibration in antitrust could evaluate its objective at
a zero denominator. Version 0.99.36 of antitrust scales the optimization
and keeps slope and cost bounds away from the singularity.

The GUI requires antitrust >= 0.99.36 and trade >= 0.8.7. Both must be
available on CRAN before resubmission. The test suite exercises all 34
registered configurations and executes generated R code for mergers,
vertical supply chains, tariffs and quotas. All 366 expectations passed
on Linux. There is no standalone vignette in this package.

## Verification on 2026-12-16

R-devel r91103, Debian 13, x86_64. R CMD check --as-cran with online
incoming checks enabled. No errors or warnings. The sole incoming note identifies the archived package as a new submission.

Tested archive SHA-256

`2c92e8cfd4acbbbd6d495d08ec2fee28bd4ceb40a57345c7dc9598435beb3ff0`
