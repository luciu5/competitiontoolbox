# Keep median and box lines equally thick across ggplot2 versions.
simulation_boxplot <- function() {
  if ("median.linewidth" %in% names(formals(ggplot2::geom_boxplot))) {
    ggplot2::geom_boxplot(stat = "identity", linewidth = 0.75, median.linewidth = 0.75)
  } else {
    ggplot2::geom_boxplot(stat = "identity", lwd = 0.75, fatten = 1)
  }
}

## Creates the graph for the Summary tab of Numerical Simulations
# Horizontal
output$plotSumATR <- renderPlot({

  if(grepl("%", input$outcomeSumATR)) ylimSumATR <- c(0,50)
  else{ylimSumATR <- c(0,350)}

  ggplot2::ggplot(data = subset(sumboxdata, Outcome == input$outcomeSumATR & shareOutThresh == input$shareOutSumATR), ggplot2::aes(x=Model, ymin=low_wisk,lower=pct25,middle=pct50,upper=pct75,ymax=high_wisk))+
    simulation_boxplot() +
    ggplot2::coord_cartesian(ylim = ylimSumATR)+
    ggplot2::theme_bw() + ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, size = 16, face = "bold"), axis.title = ggplot2::element_text(size = 13), axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 11, face = "bold")) +
    ggplot2::ylab(input$outcomeSumATR) +
    ggplot2::ggtitle(paste0(input$outcomeSumATR, ", Outside Share Less Than ", input$shareOutSumATR, "%"))

})

# Tariffs
output$plotSumTariffs <- renderPlot({

  outcome <- shiny::req(input$outcomeSumTariffs)
  units <- if (grepl("Price Change", outcome, fixed = TRUE)) "%" else "simulation monetary units"
  ggplot2::ggplot(data = subset(sumboxdata_trade, Outcome == outcome & tariffThresh == input$tariffThreshSum), ggplot2::aes(x=Model, ymin=low_wisk,lower=pct25,middle=pct50,upper=pct75,ymax=high_wisk))+
    simulation_boxplot() +
    ggplot2::theme_bw() + ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, size = 16, face = "bold"), axis.title = ggplot2::element_text(size = 13), axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 11, face = "bold")) +
    ggplot2::ylab(paste0(outcome, " (", units, ")")) +
    ggplot2::ggtitle(paste0(outcome, " at a ", input$tariffThreshSum, "% post-tariff rate"))

})


## Creates the graph for the Indices tab of Numerical Simulations
# Horizontal
output$plotIndATR <- renderPlot({

  pooled <- input$pooledIndATR == "Pooled"
  data <- subset(indicboxdata, Cut_type == input$indexIndATR &
                   shareOutThresh == input$shareOutIndATR & (Supply == "Pooled") == pooled)
  plotInd <- ggplot2::ggplot(data,
                    ggplot2::aes(x=Cut_value,ymin=low_wisk,lower=pct25,middle=pct50,upper=pct75,ymax=high_wisk)) +
    simulation_boxplot() +
    ggplot2::coord_cartesian(ylim = c(0,30)) + ggplot2::theme_bw() +
    ggplot2::xlab(input$indexIndATR) + ggplot2::ylab("Industry Price Change (%)") +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, size = 16, face = "bold"), axis.text.y = ggplot2::element_text(size=11), axis.title = ggplot2::element_text(size=13), axis.text.x = ggplot2::element_text(angle = 45,hjust = 1, size = 12)) +
    ggplot2::geom_hline(yintercept=0, col = "#d95f02",linetype = "dashed") +
    ggplot2::geom_hline(yintercept=c(1,5,10), linetype="dashed") +
    ggplot2::scale_y_continuous(breaks = c(seq(from=0, to=30, by=10), 1, 5, 10)) +
    ggplot2::ggtitle(paste0(input$indexIndATR,", Outside Share Less Than ",input$shareOutIndATR, "% (", input$pooledIndATR,")"))

  if (!pooled) {
    plotInd <- plotInd + ggplot2::facet_wrap(Supply ~ Demand, scales = "fixed", nrow = 1) +
      ggplot2::theme(axis.text.y = ggplot2::element_text(size = 7))
  }
  plotInd
})


## Number of Simulated Mergers for Summary Tab of ATR Numerical Simulations
# Horizontal
output$sumNumMergerATR <- renderUI({
  sumNumMerg <- subset(sumboxmktCnt, Outcome == input$outcomeSumATR & shareOutThresh == input$shareOutSumATR)
  sumNumMerg <- prettyNum(sum(sumNumMerg$Cnt), big.mark=",")
  HTML(paste("Examine the distribution of outcomes from", sumNumMerg, "simulated horizontal mergers."))
})

# Tariffs
output$sumNumMergerTariffs <- renderUI({
  simulations <- subset(sumboxmktCnt_trade, Outcome == input$outcomeSumTariffs &
                          tariffThresh == input$tariffThreshSum)
  count <- prettyNum(sum(simulations$Cnt), big.mark = ",")
  HTML(paste(count, "simulations with a recorded outcome at this rate."))
})


## Number of Simulated Mergers for Indices Tab of ATR Numerical Simulation
# Horizontal
output$indicNumMergerATR <- renderUI({
  indicNumMerg <- prettyNum(indicboxmktCnt$Cnt[which(indicboxmktCnt$Cut_type == input$indexIndATR & indicboxmktCnt$shareOutThresh == input$shareOutIndATR )], big.mark=",")
  HTML(paste("Examine the relationship between industry price changes and commonly used merger indices from", prettyNum((indicNumMerg), big.mark=","), "simulated horizontal mergers."))
})


## Generates captions for Summary Graph of ATR Numerical Simulations
# Horizontal
output$capSumATR <- renderText({
  captionSumATR()
})

captionSumATR <- reactive({
  switch(input$outcomeSumATR, 'Consumer Harm ($)' = "Consumer Harm Measured in Dollars.",
                              'Producer Benefit ($)' = "Producer Benefit Measured in Dollars.",
                              'Net Harm ($)' = "Consumer harm minus producer benefit, in dollars.",
                              'Industry Price Change (%)' = "Industry Price Change Measured as a Percent Change from Pre-Merger Price",
                              'Merging Party Price Change (%)' = "Merging Party Price Change as a Percent Change from Pre-Merger Price")
})

# Tariffs
output$capSumTariffs <- renderText({
  captionSumTariffs()
})

captionSumTariffs <- reactive({
  if (grepl("Price Change", input$outcomeSumTariffs, fixed = TRUE)) {
    "Price changes are percentages of the pre-tariff baseline."
  } else {
    "Welfare changes use the study’s simulation monetary units. Negative harm indicates a benefit."
  }
})


## Generates captions for Indices Graph of ATR Numerical Simulations
# Horizontal
output$capIndATR <- renderText({
  captionIndATR()
})

captionIndATR <- reactive({
  measure <- switch(input$indexIndATR,
    'UPP' = "upward pricing pressure (UPP)",
    'HHI' = "the post-merger Herfindahl-Hirschman Index (HHI)",
    'Delta HHI' = "the change in HHI from before to after the merger",
    'CMCR' = "the compensating marginal cost reduction (CMCR)",
    'Firm Count' = "the number of firms before the merger",
    'Harm2nd' = "the Harm2nd screening measure")
  paste0("The boxes show industry price changes grouped by ", measure, ".")
})






## Embed PNG figure for Summary tab of Vertical Numerical Simulations
# Vertical
output$figSummary <- renderImage({
  return(list(
    src = "www/surplussum.png",
    contentType = "image/png",
    width = "100%",
    height = "70%"
  ))
}, deleteFile = FALSE)

## Embed PNG figure for Upstream tab of Vertical Numerical Simulations
# Vertical
output$figUpstream <- renderImage({
  if (input$upstreamPlot == "By Bargaining Parameter") {
    return(list(
      src = "www/CVbargupBW.png",
      contentType = "image/png",
      width = "100%",
      height = "70%"
    ))
  } else if (input$upstreamPlot == "By Number of Firms") {
    return(list(
      src = "www/CVfirmsupBW.png",
      contentType = "image/png",
      width = "100%",
      height = "70%"
    ))
  }
}, deleteFile = FALSE)

## Embed PNG figure for Downstream tab of Vertical Numerical Simulations
# Vertical
output$figDownstream <- renderImage({
  if (input$downstreamPlot == "By Bargaining Parameter") {
    return(list(
      src = "www/CVbargdownBW.png",
      contentType = "image/png",
      width = "100%",
      height = "70%"
    ))
  } else if (input$downstreamPlot == "By Number of Firms") {
    return(list(
      src = "www/CVfirmsdownBW.png",
      contentType = "image/png",
      width = "100%",
      height = "70%"
    ))
  }
}, deleteFile = FALSE)

## Embed PNG figure for Vertical tab of Vertical Numerical Simulations
# Vertical
output$figVertical <- renderImage({
  if (input$verticalPlot == "By Bargaining Parameter") {
    return(list(
      src = "www/CVbargvertBW.png",
      contentType = "image/png",
      width = "100%",
      height = "70%"
    ))
  } else if (input$verticalPlot == "By Number of Firms") {
    return(list(
      src = "www/CVfirmsvertBW.png",
      contentType = "image/png",
      width = "100%",
      height = "70%"
    ))
  }
}, deleteFile = FALSE)



## Generate caption for Summary tab of Vertical Numerical Simulations
# Vertical
output$capSummary <- renderText({
  "Box and whisker plots summarizing the extent to which mergers affect consumer, retailer, wholesaler, and
   total surplus. Each blue box (on the left in each pair) depicts the effects assuming that retailers are playing a Bertrand pricing
   game, and each orange box (on the right in each pair) depicts the effects assuming that retailers are playing a second score
   auction game. Whiskers depict the 5th and 95th percentiles of a particular outcome, boxes depict the 25th and 75th percentiles,
   and the solid horizontal line depicts the median."
})

## Generate captions for Upstream tab of Vertical Numerical Simulations
# Vertical
output$capUpstream <- renderText({
  captionUpstream()
})

captionUpstream <- reactive({
  switch(input$upstreamPlot, 'By Bargaining Parameter' = "Box and whisker plots summarizing the extent to which mergers among two wholesalers affect consumer,
         retailer, wholesaler, and total surplus as the bargaining power of wholesalers relative to retailers changes. Each blue box (on
         the left in each pair) depicts the effects assuming that retailers are playing a Bertrand pricing game, and each orange box (on
         the right in each pair) depicts the effects assuming that retailers are playing a second score auction game. Whiskers depict the
         5th and 95th percentiles of a particular outcome, boxes depict the 25th and 75th percentiles, and the solid horizontal line depicts
         the median.",
                             'By Number of Firms' = "Box and whisker plots summarizing the extent to which mergers among two wholesalers affect consumer,
         retailer, wholesaler, and total surplus as the number of wholesalers present in a market change. Each blue box (on the left in
         each pair) depicts the effects assuming that retailers are playing a Bertrand pricing game, and each orange box (on the right in
         each pair) depicts the effects assuming that retailers are playing a second score auction game. Whiskers depict the 5th and 95th
         percentiles of a particular outcome, boxes depict the 25th and 75th percentiles, and the solid horizontal line depicts the median.")
})

## Generate captions for Downstream tab of Vertical Numerical Simulations
# Vertical
output$capDownstream <- renderText({
  captionDownstream()
})

captionDownstream <- reactive({
  switch(input$downstreamPlot, 'By Bargaining Parameter' = "Box and whisker plots summarizing the extent to which mergers among two retailers affect consumer, retailer,
         wholesaler, and total surplus as the bargaining power of wholesalers relative to retailers changes. Each blue box (on the left in
         each pair) depicts the effects assuming that retailers are playing a Bertrand pricing game, and each orange box (on the right in
         each pair) depicts the effects assuming that retailers are playing a second score auction game. Whiskers depict the 5th and 95th
         percentiles of a particular outcome, boxes depict the 25th and 75th percentiles, and the solid horizontal line depicts the median.",
                               'By Number of Firms' = "Box and whisker plots summarizing the extent to which mergers among two retailers affect consumer, retailer,
         wholesaler, and total surplus as the number of retailers present in a market change. Each blue box (on the left in each pair)
         depicts the effects assuming that retailers are playing a Bertrand pricing game, and each orange box (on the right in each pair)
         depicts the effects assuming that retailers are playing a second score auction game. Whiskers depict the 5th and 95th percentiles
         of a particular outcome, boxes depict the 25th and 75th percentiles, and the solid horizontal line depicts the median.")
})

## Generate captions for Vertical tab of Vertical Numerical Simulations
# Vertical
output$capVertical <- renderText({
  captionVertical()
})

captionVertical <- reactive({
  switch(input$verticalPlot, 'By Bargaining Parameter' = "Box and whisker plots summarizing the extent to which vertical mergers between a wholesaler and retailer
         affect consumer, retailer, wholesaler, and total surplus as the bargaining power of wholesalers relative to retailers changes. Each
         blue box (on the left in each pair) depicts the effects assuming that retailers are playing a Bertrand pricing game, and each
         orange box (on the right in each pair) depicts the effects assuming that retailers are playing a second score auction game.
         Whiskers depict the 5th and 95th percentiles of a particular outcome, boxes depict the 25th and 75th percentiles, and the solid
         horizontal line depicts the median.",
                             'By Number of Firms' = "Box and whisker plots summarizing the extent to which vertical mergers between a wholesaler and retailer affect consumer,
         retailer, wholesaler, and total surplus as the number of wholesalers and retailers present in a market change. Each blue box (on the left in
         each pair) depicts the effects assuming that retailers are playing a Bertrand pricing game, and each orange box (on the right in
         each pair) depicts the effects assuming that retailers are playing a second score auction game. Whiskers depict the 5th and 95th
         percentiles of a particular outcome, boxes depict the 25th and 75th percentiles, and the solid horizontal line depicts the median.")
})
