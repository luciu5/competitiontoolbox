mergersTemplateCode <- function(type){
  type <- match.arg(type, c("Horizontal", "Vertical"))

  if (identical(type, "Horizontal")) {
    indata <- normalize_model_inputs(type, values$inputData)
    if (!nrow(indata)) return(character())
    indata$mcDeltaInput <- NULL
    names(indata) <- sub("\n", "", names(indata), fixed = TRUE)
    spec <- model_spec(type, supply(), demand())
    combine <- isTRUE(input$combineProducts) && spec$conduct == "bertrand" && spec$demand_id == "logit"
    this_elast <- if (identical(spec$calibration, "known")) {
      script_literal(input$enterElast)
    } else {
      "NA_real_"
    }
    data_code <- paste0("simdata <- ", script_literal(indata))
    ref <- function(name) paste0("simdata$`", name, "`")
    pre_owner_ref <- ref("Pre-merger Owner")
    post_owner_ref <- ref("Post-merger Owner")

    lines <- c(
      "library(antitrust)",
      "",
      "## Load data",
      data_code,
      "",
      "prices <- as.numeric(simdata$Prices)",
      "output <- as.numeric(simdata$Output)",
      "margins <- as.numeric(simdata$Margins)",
      "mcDelta <- as.numeric(simdata$mcDelta)",
      "labels <- as.character(simdata$Name)",
      paste0("ownerPre <- 1 * outer(", pre_owner_ref, ", ", pre_owner_ref, ", \"==\")"),
      paste0("ownerPost <- 1 * outer(", post_owner_ref, ", ", post_owner_ref, ", \"==\")"),
      "missPrices <- anyNA(prices)",
      "sharesQuantity <- output / sum(output, na.rm = TRUE)",
      "shares <- sharesQuantity",
      "insideSize <- sum(output, na.rm = TRUE)",
      if (spec$demand_id %in% c("ces", "aids")) {
        c("if (!missPrices) {",
          "  shares <- prices * sharesQuantity / sum(prices * sharesQuantity, na.rm = TRUE)",
          "  insideSize <- sum(prices * output, na.rm = TRUE)",
          "}")
      },
      if (spec$conduct == "auction2nd") "if (!missPrices) margins <- margins * prices",
      paste0("mktElast <- ", this_elast),
      paste0(
        "upstreamSpec <- antitrust::model_spec(demand = ",
        shQuote(spec$demand_id), ", conduct = ", shQuote(spec$conduct),
        ", variant = ", shQuote(spec$variant), ")"
      )
    )

    if (identical(spec$conduct, "cournot") &&
        spec$demand_id %in% c("linear", "loglin")) {
      lines <- c(lines,
        "prices <- prices[which(!is.na(prices))[1L]]",
        "quantities <- as.matrix(output)",
        "margins <- as.matrix(margins)",
        paste0("labels <- list(as.character(", ref("Name"), "), as.character(",
               ref("Name"), "[1L]))")
      )
    } else if (spec$demand_id %in% c("linear", "loglin")) {
      lines <- c(lines, "quantities <- output")
    }

    homogeneous_cournot <- identical(spec$conduct, "cournot") &&
      spec$demand_id %in% c("linear", "loglin")
    revenue_code <- if (spec$demand_id %in% c("ces", "aids")) {
      "missPrices"
    } else {
      "FALSE"
    }
    levels_code <- if (spec$conduct == "auction2nd") "missPrices" else "FALSE"
    market_summary_code <- c(
      if (homogeneous_cournot) {
        c("baseline_shares <- output / sum(output)",
          "market <- antitrust::summary(simres, market = TRUE, levels = FALSE)",
          paste0("cournot_market <- ", paste(deparse(cournot_market), collapse = "\n")),
          "market_summary <- cournot_market(simres, market)")
      } else {
        c(paste0("baseline_shares <- antitrust::calcShares(simres, preMerger = TRUE, revenue = ",
                 revenue_code, ")"),
          "baseline_shares <- baseline_shares / sum(baseline_shares, na.rm = TRUE)",
          if (spec$demand_id %in% c("ces", "aids")) {
            c(paste0("price_free_market <- ", paste(deparse(price_free_market), collapse = "\n")),
              "if (missPrices) {",
              "  market_summary <- price_free_market(details)",
              "} else {",
              "  invisible(capture.output(market_summary <- antitrust::summary(simres, revenue = FALSE, levels = FALSE, market = TRUE)))",
              "}")
          } else {
            paste0("invisible(capture.output(market_summary <- antitrust::summary(simres, revenue = FALSE, levels = ",
                   levels_code, ", market = TRUE)))")
          })
      },
      if (spec$conduct == "auction2nd") {
        c("if (missPrices) {",
          "  market_summary[['Industry Price Change ($/unit)']] <- antitrust::calcPriceDelta(simres, levels = TRUE, market = TRUE)",
          "  market_summary[['Merging Party Price Change ($/unit)']] <- antitrust::calcPriceDelta(simres, levels = TRUE, party = TRUE)",
          "}")
      },
      "pre_hhi <- antitrust::HHI(baseline_shares, owner = ownerPre)",
      "post_hhi <- antitrust::HHI(baseline_shares, owner = ownerPost)",
      "market_summary[['HHI Change']] <- NULL",
      "market_summary <- data.frame('Pre-Merger HHI' = round(pre_hhi),",
      "  'HHI Change' = round(post_hhi - pre_hhi), market_summary, check.names = FALSE)",
      "market_summary <- market_summary[, !vapply(market_summary, function(x) all(is.na(x)), logical(1)), drop = FALSE]",
      "print(market_summary, row.names = FALSE)"
    )
    fit_args <- c(
      "  spec = upstreamSpec",
      "  prices = prices",
      if (!homogeneous_cournot) "  shares = shares" else NULL,
      "  margins = margins",
      if (spec$demand_id %in% c("linear", "loglin")) "  quantities = quantities" else NULL,
      "  ownerPre = ownerPre",
      if (identical(spec$calibration, "known") || identical(spec$conduct, "cournot")) {
        "  mktElast = mktElast"
      } else {
        NULL
      },
      if (!homogeneous_cournot) "  insideSize = insideSize" else NULL,
      "  labels = labels"
    )
    if (combine) {
      return(c(lines, "", "fit <- antitrust::calibrate_model(", paste0(fit_args, collapse = ",\n"), ")",
        "change <- antitrust::counterfactual(ownership = ownerPost, costs = setNames(mcDelta, labels), combine = TRUE)",
        "simres <- antitrust::simulate(fit, change)",
        "details <- antitrust::compare(simres, market = FALSE, outcomes = c('price', 'quantity'))",
        "market_summary <- antitrust::compare(simres, market = TRUE, outcomes = c('quantity', 'profit'))",
        "antitrust::elast(fit, preMerger = TRUE)", "antitrust::calcDiagnostics(fit)",
        "checks <- antitrust::checkEquilibrium(simres)", "print(checks)"))
    }
    lines <- c(lines,
      "",
      "## Calibrate the observed market and simulate the merger",
      "fit <- antitrust::calibrate_model(",
      paste0(fit_args, collapse = ",\n"),
      ")",
      "change <- antitrust::counterfactual(ownership = ownerPost, costs = mcDelta)",
      "simres <- antitrust::simulate(fit, change)",
      "",
      "## Details tab results",
      paste0("details <- antitrust::summary(simres, revenue = ", revenue_code,
             ", levels = ", levels_code, ", market = FALSE, insideOnly = TRUE)"),
      "",
      "## Summary tab results",
      market_summary_code,
      "",
      "## Elasticities tab results (pre-merger only)",
      "antitrust::elast(simres, preMerger = TRUE, market = TRUE)",
      "antitrust::elast(simres, preMerger = TRUE, market = FALSE)",
      "",
      "## Diagnostics tab results",
      "antitrust::calcDiagnostics(simres)",
      "checks <- antitrust::checkEquilibrium(simres)",
      "print(checks)"
    )
    return(lines)
  }

  indata <- normalize_model_inputs(type, valuesVertical$inputData)
  if (!nrow(indata)) return(character())
  spec <- model_spec("Vertical", supply(), demand())
  ref <- function(name) paste0("simdata$`", name, "`")
  data_code <- script_literal(indata)
  data_code <- paste0("simdata <- ", data_code)

  lines <- c(
    "library(vertical)",
    "",
    "## Load data",
    data_code,
    "",
    paste0("pricesDown <- as.numeric(", ref("pricesDown"), ")"),
    paste0("sharesDown <- as.numeric(", ref("sharesDown"), ")"),
    paste0("marginsDown <- as.numeric(", ref("marginsDown"), ")"),
    paste0("pricesUp <- as.numeric(", ref("pricesUp"), ")"),
    paste0("marginsUp <- as.numeric(", ref("marginsUp"), ")"),
    paste0("ownerPreDown <- as.character(", ref("ownerPreDown"), ")"),
    paste0("ownerPostDown <- as.character(", ref("ownerPostDown"), ")"),
    paste0("ownerPreUp <- as.character(", ref("ownerPreUp"), ")"),
    paste0("ownerPostUp <- as.character(", ref("ownerPostUp"), ")"),
    paste0("labels <- as.character(", ref("Name"), ")"),
    paste0(
      "verticalSpec <- vertical::model_spec(demand = ",
      shQuote(spec$demand_id), ", conduct = ", shQuote(spec$conduct),
      ", variant = ", shQuote(spec$variant), ")"
    ),
    "",
    "## Calibrate the observed supply chain and simulate the merger",
    "fit <- vertical::calibrate_model(",
    "  spec = verticalSpec,",
    "  prices = pricesDown,",
    "  shares = sharesDown,",
    "  margins = marginsDown,",
    "  ownerPre = ownerPreDown,",
    "  pricesUp = pricesUp,",
    "  marginsUp = marginsUp,",
    "  ownerPreUp = ownerPreUp,",
    "  priceOutside = 0,",
    "  labels = labels",
    ")",
    "change <- vertical::counterfactual(ownership = list(up = ownerPostUp, down = ownerPostDown))",
    "simres_vert <- vertical::simulate(fit, change)",
    "",
    "## Summary tab results",
    "## Without total market size, welfare is normalized by shares.",
    "market_summary <- vertical::summary(simres_vert, market = TRUE)",
    "",
    "## Details tab results",
    "details <- vertical::summary(simres_vert, market = FALSE)",
    "",
    "## Diagnostics tab results",
    "vertical::calcDiagnostics(simres_vert)",
    "checks <- vertical::checkEquilibrium(simres_vert)",
    "print(checks)"
  )
  lines
}
