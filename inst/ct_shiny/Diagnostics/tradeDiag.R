# Shared with copied scripts. Keep this function independent of Shiny state.
trade_diagnostics <- function(sim, data, elasticity, revenue, homogeneous) {
  # calcDiagnostics() defaults to quantity shares. Calculate the gaps from
  # the displayed values so that revenue models use the same denominator.
  gap <- function(observed, fitted) {
    change <- (1 - observed / fitted) * 100
    change[!is.finite(change)] <- NA_real_
    change
  }
  prices <- data$Prices
  if (homogeneous) prices <- prices[which(!is.na(prices))[1L]]
  output <- data$Output
  if (revenue && !anyNA(prices)) output <- prices * output
  shares <- output / sum(output)
  fitted_prices <- as.numeric(trade::calcPrices(sim, preMerger = TRUE))
  fitted_margins <- as.numeric(trade::calcMargins(sim, preMerger = TRUE))
  fitted_shares <- as.numeric(trade::calcShares(sim, preMerger = TRUE, revenue = revenue))
  fitted_shares <- fitted_shares / sum(fitted_shares)
  fitted_elasticity <- trade::elast(sim, preMerger = TRUE, market = TRUE)
  products <- data.frame(
    "Inputted Prices" = prices,
    "Fitted Prices" = fitted_prices,
    "Price Change (%)" = gap(prices, fitted_prices),
    "Inputted Shares (%)" = shares * 100,
    "Fitted Shares (%)" = fitted_shares * 100,
    "Share Change (%)" = gap(shares, fitted_shares),
    "Inputted Margins" = data$Margins,
    "Fitted Margins" = fitted_margins,
    "Margin Change (%)" = gap(data$Margins, fitted_margins),
    row.names = as.character(data$Name), check.names = FALSE
  )
  if (homogeneous) products[-1, 1:3] <- NA_real_
  market <- data.frame(
    "Inputted Elasticity" = elasticity,
    "Fitted Elasticity" = fitted_elasticity,
    "Elasticity Change (%)" = gap(elasticity, fitted_elasticity),
    check.names = FALSE
  )
  list(products = products, market = market)
}

tradeDiag <- function(res, mktElast = FALSE) {
  spec <- model_result_spec(res)
  diagnostics <- trade_diagnostics(
    res, model_result_inputs(res), attr(res, "ct_mktElast", exact = TRUE),
    revenue = model_uses_revenue_shares(res),
    homogeneous = model_is_cournot(res) && spec$demand_id != "logit"
  )
  if (mktElast) diagnostics$market else diagnostics$products
}
