
## Display hot inputData
# Horizontal
output$hot <- renderRHandsontable({

  inputData <- values[["inputData"]]

  prices <- inputData[,"Prices \n($/unit)"]
  output <- inputData[,grepl("Quantities|Revenue",colnames(inputData), perl=TRUE)]

  missPrices <- isTRUE(any(is.na(prices[!is.na(output)])))

  if(input$supply == "2nd Score Auction"){colnames(inputData)[grepl("Cost Changes",colnames(inputData))] <-'Post-merger\n Cost Changes\n($/unit)'}
  else{colnames(inputData)[grepl("Cost Changes",colnames(inputData))] <-'Post-merger\n Cost Changes\n(Proportion)'}

  if(missPrices && input$supply == "2nd Score Auction"){colnames(inputData)[grepl("Margins",colnames(inputData))] <- "Margins\n ($/unit)"}
  else{colnames(inputData)[grepl("Margins",colnames(inputData))] <- "Margins\n (p-c)/p"}

  if (missPrices && model_demand_id(demand()) %in% c("ces", "aids")){colnames(inputData)[grepl("Quantities",colnames(inputData))] <- "Revenues"}
  else{{colnames(inputData)[grepl("Revenues",colnames(inputData))] <- "Quantities"}}

  if (!is.null(inputData))
    rhandsontable(inputData, stretchH = "all", contextMenu = FALSE ) %>% hot_col(col = 1:ncol(inputData), valign = "htMiddle") %>%
    hot_col(col = which(sapply(inputData, is.numeric)), halign = "htCenter") %>% hot_cols(columnSorting = TRUE)
})

# Vertical
output$hotVertical <- renderRHandsontable({

  inputData <- valuesVertical$inputData
  missPricesDown <- isTRUE(any(is.na(inputData$pricesDown[!is.na(inputData$sharesDown)])))
  missPricesUp <- isTRUE(any(is.na(inputData$pricesUp[!is.na(inputData$sharesDown)])))

  ### UNNECESSARY DUE TO VERTICAL.BARG() INPUT CONSTRAINTS, BUT KEEP FOR NOW (DISCUSS WITH CHARLES):
  if(missPricesDown && input$supplyVertical == "2nd Score Auction"){colnames(inputData)[grepl("marginsDown", colnames(inputData))] <- "marginsDown\n ($/unit)"}
  else{colnames(inputData)[grepl("marginsDown", colnames(inputData))] <- "marginsDown\n (p-c)/p"}

  if(missPricesUp && input$supplyVertical == "2nd Score Auction"){colnames(inputData)[grepl("marginsUp", colnames(inputData))] <- "marginsUp\n ($/unit)"}
  else{colnames(inputData)[grepl("marginsUp", colnames(inputData))] <- "marginsUp\n (p-c)/p"}

  if (!is.null(inputData))
    rhandsontable(inputData, stretchH = "all", contextMenu = FALSE ) %>% hot_col(col = 1:ncol(inputData), valign = "htMiddle") %>%
    hot_col(col = which(sapply(inputData, is.numeric)), halign = "htCenter") %>% hot_cols(columnSorting = TRUE)
})



## Display summary results from mergersSummary
# Horizontal
output$results <-

  renderTable({

    if(input$inTabset != "respanel" || input$simulate == 0 || is.null(values[["sim"]])){return()}

    validate(need(!is.null(values$market), "Market summary unavailable. See Messages."))
    values$market

  }, na = "", digits = 1)

# Vertical
output$resultsVertical <-

  renderTable({

    if(input$inTabsetVertical != "respanelVertical" || input$simulateVertical == 0 || is.null(valuesVertical[["sim"]])){return()}

    validate(need(!is.null(valuesVertical$market), "Market summary unavailable. See Messages."))
    valuesVertical$market

  }, na = "", digits = 1)



## Generate no-purchase shares in Details tab
# Horizontal
output$results_shareOut <- renderTable({

  if(input$inTabset != "detpanel" || input$simulate == 0  || is.null(values[["sim"]])){return()}

  mergersNoPurch(values[["sim"]])

}, rownames = TRUE, digits = 1, align = "c")

# Vertical
output$results_shareOutVertical <- renderTable({

  if(input$inTabsetVertical != "detpanelVertical" || input$simulateVertical == 0  || is.null(valuesVertical[["sim"]])){return()}

  mergersNoPurch(valuesVertical[["sim"]])

}, rownames = TRUE, digits = 1, align = "c")



## Display detailed summary values to details tab
# Horizontal
output$results_detailed <- renderTable({

  if(input$inTabset != "detpanel" || input$simulate == 0 || is.null(values[["sim"]])){return()}

  validate(need(!is.null(values$details), "Product details unavailable. See Messages."))
  values$details

}, digits = 2)

# Vertical
output$results_detailedVertical <- renderTable({

  if(input$inTabsetVertical != "detpanelVertical" || input$simulateVertical == 0 || is.null(valuesVertical[["sim"]])){return()}

  capture.output(result <- vertical::summary(valuesVertical$sim, market = FALSE))
  data.frame(Name = rownames(result), result, check.names = FALSE)

}, digits = 2)



## Display market elasticity in Elasticities tab
# Horizontal
output$results_mktelast <- renderTable({

  if(input$inTabset != "elastpanel" || input$simulate == 0 || is.null(values[["sim"]])){return()}

  if(input$pre_elast == "Pre-Merger"){ preMerger = TRUE}
  else{preMerger = FALSE}

  res <- as.matrix(antitrust::elast(horizontal_report_state(values[["sim"]], preMerger), preMerger=preMerger, market = TRUE))
  colnames(res) <- "Market"
  res

}, rownames = FALSE)

# Vertical
output$results_mktelastVertical <- renderTable({

  if(input$inTabsetVertical != "elastpanelVertical" || input$simulateVertical == 0 || is.null(valuesVertical[["sim"]])){return()}

  if(input$pre_elastVertical == "Pre-Merger"){preMerger = TRUE}
  else{preMerger = FALSE}

  res <- as.matrix(vertical::elast(valuesVertical[["sim"]], preMerger = preMerger, market = TRUE))
  colnames(res) <- "Market"
  res

}, rownames = FALSE)



## Display elasticities to Elasticities tab
# Horizontal
output$results_elast <- renderTable({

  if(input$inTabset != "elastpanel" || input$simulate == 0 || is.null(values[["sim"]])){return()}

  if(input$pre_elast == "Pre-Merger"){preMerger = TRUE}
  else{preMerger = FALSE}

  if(model_supports_diversion(values[["sim"]]) && input$diversions){
    res <- antitrust::diversion(horizontal_report_state(values[["sim"]], preMerger), preMerger = preMerger)
  }
  else{res <- antitrust::elast(horizontal_report_state(values[["sim"]], preMerger), preMerger = preMerger)}
  sim <- values[["sim"]]
  if (!preMerger && !is.null(attr(sim, "equilibrium_baseline", exact = TRUE))) {
    active <- match(sim@labels[sim@subset], rownames(res))
    if (anyNA(active)) active <- which(sim@subset)
    res <- res[active, active, drop = FALSE]
  }
  res <- format_elasticity_table(res, sim)

  res

}, rownames = TRUE)

# Vertical
output$results_elastVertical <- renderTable({

  if(input$inTabsetVertical != "elastpanelVertical" || input$simulateVertical == 0 || is.null(valuesVertical[["sim"]])){return()}

  if(input$pre_elastVertical == "Pre-Merger"){preMerger = TRUE}
  else{preMerger = FALSE}

  if(model_supports_diversion(valuesVertical[["sim"]]) && input$diversionsVertical){
    res <- vertical::diversion(valuesVertical[["sim"]], preMerger = preMerger)
  }
  else{res <- vertical::elast(valuesVertical[["sim"]], preMerger = preMerger)}
  res <- format_elasticity_table(res, valuesVertical[["sim"]])

  res

}, rownames = TRUE)



## Display inputted vs fitted mkt elasticity in Diagnostics tab
# Horizontal
output$results_diag_elast <- renderTable({

  if(input$inTabset != "diagpanel" || input$simulate == 0 || is.null(values[["sim"]])){return()}

  res <- mergersDiag(values[["sim"]], mktElast = TRUE)
  res

}, digits = 2, rownames = FALSE, align = "c")

# Vertical
output$results_diag_elastVertical <- renderTable({

  if(input$inTabsetVertical != "diagpanelVertical" || input$simulateVertical == 0 || is.null(valuesVertical[["sim"]])){return()}

  ##
  ## UNCLEAR what to do here. Should we look at upstream or downstream margins/prices/etc to calculate the fitted mkt elasticity?
  ## See mergersDiag.R
  ##

  res <- mergersDiag(valuesVertical[["sim"]], mktElast = TRUE)
  res

}, digits = 2, rownames = FALSE, align = "c")



## Display diagnostic data to Diagnostics tab
# Horizontal
output$results_diagnostics <- renderTable({

  if(input$inTabset!= "diagpanel" || input$simulate == 0 || is.null(values[["sim"]])){return()}

  res <- mergersDiag(values[["sim"]])
  res

}, digits = 2, rownames = TRUE, align = "c")

# Vertical
output$results_diagnosticsVertical <- renderTable({

  if(input$inTabsetVertical != "diagpanelVertical" || input$simulateVertical == 0 || is.null(valuesVertical[["sim"]])){return()}

  ##
  ## UNCLEAR what to do here. Should we look at upstream or downstream margins/prices/etc. to calculate the diagnostic data?
  ## See mergersDiag.R
  ##

  res <- mergersDiag(valuesVertical[["sim"]])
  res

}, digits = 2, rownames = FALSE, align = "c")



## Identify whether the model is over-identified in Diagnostics tab
# Horizontal
output$overIDText <- renderText({

  if(is.null(values[["inputData"]])){return()}

  isOverID(input$supply, input$calcElast, values[["inputData"]])
})

# Vertical
output$overIDTextVertical <- renderText({

  if(is.null(valuesVertical[["inputData"]])){return()}

  ##
  ## UNCLEAR what to do here. Market elasticity (calcElastVertical) is not a user input...
  ## I think all the vertical merger sims are just-identified if the bargaining parameter is held fixed?
  ##

  #isOverID(input$supplyVertical, input$calcElastVertical, valuesVertical[["inputData"]])  # There is no "calcElastVertical"!
})



## Display parameters to Diagnostics tab
# Horizontal
output$parameters <- renderPrint({

  if(input$inTabset != "diagpanel" || input$simulate == 0  || is.null(values[["sim"]])){return()}

  print(antitrust::getParms(values[["sim"]], digits = 2))
})

# Vertical
output$parametersVertical <- renderPrint({

  if(input$inTabsetVertical != "diagpanelVertical" || input$simulateVertical == 0  || is.null(valuesVertical[["sim"]])){return()}

  print(vertical::getParms(valuesVertical[["sim"]], digits = 2))
})



## Display template code to the R Code tab
# Horizontal
output$results_code <- renderPrint({

  if(input$inTabset != "codepanel"){return()}

  cat(req(values$code), sep = "\n")
})

# Vertical
output$results_codeVertical <- renderPrint({

  if(input$inTabsetVertical != "codepanelVertical"){return()}

  cat(req(valuesVertical$code), sep = "\n")
})



## Display warnings to Messages tab
# Horizontal
output$warnings <- renderText({

  if(input$inTabset!= "msgpanel" || input$simulate == 0 || is.null(values[["msg"]]$warning)){return()}

  paste(values[["msg"]]$warning, collapse = "\n")
})

# Vertical
output$warningsVertical <- renderText({

  if(input$inTabsetVertical != "msgpanelVertical" || input$simulateVertical == 0 || is.null(valuesVertical[["msg"]]$warning)){return()}

  paste(valuesVertical[["msg"]]$warning, collapse = "\n")
})



## Display errors to Messages tab
# Horizontal
output$errors <- renderText({

  if(input$inTabset!= "msgpanel" || input$simulate == 0 || is.null(values[["msg"]]$error)){cat(return())}

  paste(values[["msg"]]$error, collapse = "\n")
})

# Vertical
output$errorsVertical <- renderText({

  if(input$inTabsetVertical != "msgpanelVertical" || input$simulateVertical == 0 || is.null(valuesVertical[["msg"]]$error)){cat(return())}

  paste(valuesVertical[["msg"]]$error, collapse = "\n")
})



## ENDOGENIZE DIRECTIONS FOR VERTICAL SIMULATIONS
output$directionsVertical <- renderUI({
  #sumNumMerg <- subset(sumboxmktCnt, Outcome == input$outcomeSumATR & shareOutThresh == input$shareOutSumATR)
  if (input$mergerTypeVertical == "Upstream") {
    HTML(paste("Click Simulate to run an upstream merger between 'U1' and 'U2'."))
  } else if (input$mergerTypeVertical == "Downstream") {
    HTML(paste("Click Simulate to run a downstream merger between 'D1' and 'D2'."))
  } else if (input$mergerTypeVertical == "Vertical") {
    HTML(paste("Click Simulate to run a vertical merger between 'U1' and 'D1'."))
  }
})
