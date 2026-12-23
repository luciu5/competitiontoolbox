
mergersNoPurch <- function(sim) {

  if(!model_supports_no_purchase_share(sim)){return()}

  isCES <- model_uses_revenue_shares(sim)
  calc_shares <- if (model_is_vertical(sim)) vertical::calcShares else antitrust::calcShares
  calc_revenues <- if (model_is_vertical(sim)) vertical::calcRevenues else antitrust::calcRevenues

  baseline <- if (model_is_vertical(sim)) sim else horizontal_report_state(sim, TRUE)
  res <- data.frame('No-purchase\n Share (%)'= c(
            1 - sum(calc_shares(baseline, preMerger = TRUE, revenue = isCES)),
            1 - sum(calc_shares(sim, preMerger = FALSE, revenue = isCES))), check.names = FALSE)*100

  post_revenue <- if (!is.null(attr(sim, "equilibrium_baseline", exact = TRUE))) {
    sum(sim@pricePost[sim@subset] * antitrust::calcQuantities(sim, FALSE)[sim@subset])
  } else calc_revenues(sim, preMerger = FALSE, market = TRUE)
  pre_revenue <- calc_revenues(baseline, preMerger = TRUE, market = TRUE)
  res$'Revenues ($)' <- as.integer(round(c(pre_revenue, post_revenue)))

  rownames(res) <- c("Pre-Merger", "Post-Merger")

  spec <- model_result_spec(sim)
  if(identical(spec$demand_id, "aids")) res$'No-purchase\n Share (%)' <- NULL

  return(res)
}
