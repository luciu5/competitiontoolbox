The app uses 34 configurations in R/modelRegistry.R. Each configuration
selects a public model_spec() from antitrust, vertical or trade.

Inputs supplies the editable grids and control values. The registry normalizes
the grid before simulation. Simulations calibrates the observed market with
calibrate_model(), defines a counterfactual() and calls simulate(). Each
session retains the fitted baseline and the simulation inputs with the result.

Summary and Details prepare market and product reports. Diagnostics compares
entered values with the calibrated baseline. The Diagnostics tab also shows
the upstream checkEquilibrium() report for the baseline and counterfactual.

Output renders the existing tabs. The template functions in R generate the
standalone script shown in R Code from the same scenario. Click Simulate
after editing the inputs to update both results and code.

Numerical Simulations displays stored results and images from www. For an
interactive walkthrough, open the gui-to-r-merger package vignette.
