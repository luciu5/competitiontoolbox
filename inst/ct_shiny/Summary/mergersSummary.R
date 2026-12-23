# Most horizontal models report concentration, a Paasche price change and
# welfare directly. These two cases need a different public report.
price_free_market <- function(details) {
  parties <- details$isParty == "*"
  weighted_change <- function(rows) {
    if (!any(rows)) return(NA_real_)
    stats::weighted.mean(details$priceDelta[rows], details$sharesPost[rows], na.rm = TRUE)
  }
  data.frame(
    "Industry Price Change (%)" = weighted_change(rep(TRUE, nrow(details))),
    "Merging Party Price Change (%)" = weighted_change(parties),
    check.names = FALSE
  )
}

cournot_market <- function(sim, market) {
  # A homogeneous market has one price. The upstream market table reports
  # that price and aggregate quantities, with welfare available separately.
  harm <- antitrust::CV(sim)
  benefit <- sum(antitrust::calcProducerSurplus(sim, preMerger = FALSE) -
                 antitrust::calcProducerSurplus(sim, preMerger = TRUE))
  data.frame(
    "Industry Price Change (%)" = market$priceDelta,
    "Compensating Marginal Cost Reduction (%)" = as.numeric(antitrust::cmcr(sim)),
    "Consumer Harm ($)" = harm,
    "Producer Benefit ($)" = benefit,
    "Difference ($)" = harm - benefit,
    check.names = FALSE
  )
}

mergersSummary <- function(res) {
  if (!is.null(attr(res, "equilibrium_baseline", exact = TRUE))) {
    return(as.data.frame(antitrust::compare(res, market = TRUE, outcomes = c("quantity", "profit")))[
      c("outcome", "pre", "post", "delta")])
  }
  inputs <- model_result_inputs(res)
  homogeneous <- model_is_cournot(res) &&
    model_result_spec(res)$demand_id %in% c("linear", "loglin")
  revenue <- model_uses_revenue_shares(res) && anyNA(inputs$Prices)
  levels <- model_is_auction(res) && anyNA(inputs$Prices)

  if (revenue) {
    capture.output(details <- antitrust::summary(
      res, revenue = TRUE, levels = FALSE, market = FALSE, insideOnly = TRUE
    ))
    market <- price_free_market(details)
  } else {
    capture.output(market <- antitrust::summary(
      res, revenue = FALSE, levels = levels, market = TRUE
    ))
    if (homogeneous) market <- cournot_market(res, market)
    # Price-free auctions report dollars per unit. The summary method
    # applies percentage scaling to these two columns even in levels mode.
    if (levels) {
      market[["Industry Price Change ($/unit)"]] <-
        antitrust::calcPriceDelta(res, levels = TRUE, market = TRUE)
      market[["Merging Party Price Change ($/unit)"]] <-
        antitrust::calcPriceDelta(res, levels = TRUE, party = TRUE)
    }
  }

  # Use the same baseline shares under both ownership structures. Round
  # once, after differencing, so floating-point noise cannot drop a point.
  shares <- if (homogeneous) inputs$Output else {
    antitrust::calcShares(res, preMerger = TRUE, revenue = revenue)
  }
  shares <- shares / sum(shares, na.rm = TRUE)
  pre <- antitrust::HHI(shares, owner = inputs[["Pre-merger\n Owner"]])
  post <- antitrust::HHI(shares, owner = inputs[["Post-merger\n Owner"]])
  market[["HHI Change"]] <- NULL
  result <- data.frame("Pre-Merger HHI" = round(pre), "HHI Change" = round(post - pre),
                       market, check.names = FALSE, row.names = NULL)
  result <- result[, !vapply(result, function(x) all(is.na(x)), logical(1)), drop = FALSE]
  dollars <- endsWith(names(result), "($)")
  if (!any(dollars)) return(result)

  total <- antitrust::calcRevenues(res, preMerger = FALSE, market = TRUE)
  if (!is.finite(total) || total == 0) return(result)
  percentages <- result[1, dollars, drop = FALSE] * 100 / total
  result[2, ] <- NA_real_
  for (field in names(percentages)) {
    result[[field]] <- c(sprintf("%.1f", result[[field]][1]),
                         sprintf("(%.1f%%)", percentages[[field]]))
  }
  result
}

merger_details <- function(sim) {
  if (!is.null(attr(sim, "equilibrium_baseline", exact = TRUE))) {
    return(as.data.frame(antitrust::compare(sim, market = FALSE, outcomes = c("price", "quantity")))[
      c("entity_id", "outcome", "pre", "post", "delta")])
  }
  missing <- anyNA(model_result_inputs(sim)$Prices)
  levels <- model_is_auction(sim) && missing
  capture.output(details <- antitrust::summary(
    sim, revenue = model_uses_revenue_shares(sim) && missing,
    market = FALSE, levels = levels, insideOnly = TRUE
  ))
  if ("plant" %in% names(details)) {
    return(data.frame(
      "Merging Party" = details$isParty, Name = details$plant,
      "Pre-Merger Price" = details$pricePre, "Post-Merger Price" = details$pricePost,
      "Price Change (%)" = details$priceDelta,
      "Pre-Merger Quantity" = details$quantityPre, "Post-Merger Quantity" = details$quantityPost,
      "Output Change (%)" = details$outDelta, check.names = FALSE
    ))
  }
  result <- data.frame(
    "Merging Party" = details$isParty, Name = rownames(details),
    "Pre-Merger Price" = details$pricePre, "Post-Merger Price" = details$pricePost,
    "Price Change (%)" = details$priceDelta,
    "Pre-Merger Share (%)" = details$sharesPre, "Post-Merger Share (%)" = details$sharesPost,
    "Share Change (%)" = details$outputDelta, check.names = FALSE
  )
  if (levels) {
    names(result)[5] <- "Price Change ($/unit)"
    names(result)[8] <- "Share Change (percentage points)"
  }
  parties <- details$isParty == "*"
  if (any(parties)) {
    reduction <- tryCatch(antitrust::cmcr(sim, levels = levels), error = function(e) {
      warning("Compensating marginal cost reduction unavailable. ", conditionMessage(e),
              call. = FALSE)
      NULL
    })
    if (length(reduction) == sum(parties) && !all(is.na(reduction))) {
      label <- if (levels) "Compensating Marginal Cost Reduction ($/unit)" else
        "Compensating Marginal Cost Reduction (%)"
      result[[label]] <- NA_real_
      result[[label]][parties] <- reduction
    }
  }
  result
}
