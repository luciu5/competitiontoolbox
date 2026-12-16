
#' Box Plot Statistics for "Indices" Tab
#'
#' A dataset containing the summary statistics necessary to make boxplots according to supply, demand,
#' and percent of outside share for horizontal mergers. This allows for examination of the
#' relationship between industry price changes and commonly used merger indices.
#'
#' @format A data frame with 2,652 rows and 10 variables
#' \describe{
#'   \item{Cut_type}{Firm Count, HHI, Delta HHI, UPP, CMCR, Harm2nd}
#'   \item{Cut_value}{axis units depending on Cut_type}
#'   \item{shareOutThresh}{outside share threshold in percent (20--70)}
#'   \item{Supply}{pooled, bertrand, cournot, auction, bargaining}
#'   \item{Demand}{pooled, log, logit, aids, ces, linear}
#'   \item{high_wisk}{upper boxplot whisker}
#'   \item{low_wisk}{lower boxplot whisker}
#'   \item{pct25}{25th percentile boxplot line}
#'   \item{pct50}{50th percentile boxplot line}
#'   \item{pct75}{75th percentile boxplot line}
#' }
#' @references Taragin, C., & Loudermilk, M. (2019). Using measures of competitive harm for optimal screening of horizontal mergers. mimeo.\doi{10.13140/RG.2.2.30872.85760/1}.
"indicboxdata"

#' Number of Monte Carlo Simulations Performed in "Indices" Tab
#'
#' A dataset containing the information necessary to calculate the number of merger
#' simulations used to generate the plots for the "Indices" tab of "Numerical Simulations" for
#' Horizontal Mergers based on the index of interest.
#'
#' @format A data frame with 36 rows and 3 variables
#' \describe{
#'   \item{Cut_type}{Firm Count, HHI, Delta HHI, UPP, CMCR, Harm2nd}
#'   \item{Cnt}{number of horizontal merger simulations}
#'   \item{shareOutThresh}{outside share threshold in percent (20--70)}
#' }
#' @references Taragin, C., & Loudermilk, M. (2019). Using measures of competitive harm for optimal screening of horizontal mergers. mimeo.\doi{10.13140/RG.2.2.30872.85760/1}.
"indicboxmktCnt"


#' Box Plot Statistics for "Summary" Tab for Horizontal Mergers
#'
#' A dataset containing the summary statistics necessary to make boxplots according to supply, demand,
#' and percent of outside share for horizontal mergers so as to examine the
#' distribution of outcomes.
#'
#' @format A data frame with 210 rows and 10 variables
#' \describe{
#'   \item{Demand}{log, logit, aids, ces, linear}
#'   \item{Model}{cournot:log, cournot: linear, bertrand:aids, bertrand:logit, bertrand:ces, auction:logit}
#'   \item{Outcome}{post-Merger index of interest (Industry Price Change (percent), Merging Party Price Change (percent), Consumer Harm (dollars), Producer Benefit (dollars), Net Harm (dollars)}
#'   \item{Supply}{bertrand, cournot, auction}
#'   \item{high_wisk}{upper boxplot whisker}
#'   \item{low_wisk}{lower boxplot whisker}
#'   \item{pct25}{25th percentile boxplot line}
#'   \item{pct50}{50th percentile boxplot line}
#'   \item{pct75}{75th percentile boxplot line}
#'   \item{shareOutThresh}{outside share threshold in percent (20--70) }
#' }
#' @references Taragin, C., & Loudermilk, M. (2019). Using measures of competitive harm for optimal screening of horizontal mergers. mimeo.\doi{10.13140/RG.2.2.30872.85760/1}.
"sumboxdata"


#' Number of Monte Carlo Simulations Performed in "Summary" Tab for Horizontal Mergers
#'
#' A dataset containing the information necessary to calculate the number of merger
#' simulations used to generate the plots for the Summary tab of Numerical Simulations for Horizontal Mergers.
#'
#' @format A data frame with 30 rows and 3 variables
#' \describe{
#'   \item{Outcome}{post-Merger indice of interest (Industry Price Change (percent), Merging Party Price Change (percent), Consumer Harm (dollars), Producer Benefit (dollars), Net Harm (dollars)}
#'   \item{Cnt}{number of horizontal merger simulations}
#'   \item{shareOutThresh}{outside share threshold in percent (20--70)}
#' }
#' @references Taragin, C., & Loudermilk, M. (2019). Using measures of competitive harm for optimal screening of horizontal mergers. mimeo.\doi{10.13140/RG.2.2.30872.85760/1}.
"sumboxmktCnt"


#' Box Plot Statistics for "Summary" Tab for Tariffs
#'
#' A dataset containing the summary statistics necessary to make boxplots according to supply, demand,
#' and tariff percentage for tariffs so as to examine the
#' distribution of outcomes.
#'
#' @format A data frame with 162 rows and 10 variables
#' \describe{
#'   \item{Demand}{Linear, CES, Logit}
#'   \item{Model}{Cournot:Linear, Bertrand:CES, Bertrand:Logit, Auction2nd:Logit, Bargaining:Logit, Monopolistic Competition:CES, Monopolistic Competition:Logit}
#'   \item{Outcome}{Consumer Harm, Domestic Firm Benefit, Foreign Firm Harm, Industry Price Change, Net Domestic Harm, Net Total Harm, Domestic Firm Price Change, Foreign Firm Price Change}
#'   \item{Supply}{Cournot, Bertrand, Auction2nd, Bargaining, Monopolistic Competition}
#'   \item{high_wisk}{upper boxplot whisker}
#'   \item{low_wisk}{lower boxplot whisker}
#'   \item{pct25}{25th percentile boxplot line}
#'   \item{pct50}{50th percentile boxplot line}
#'   \item{pct75}{75th percentile boxplot line}
#'   \item{tariffThresh}{tariff threshold in percent (10--30)}
#' }
#' @references Taragin, C., & Loudermilk, M. (2019). Using measures of competitive harm for optimal screening of horizontal mergers. mimeo.\doi{10.13140/RG.2.2.30872.85760/1}.
"sumboxdata_trade"


#' Number of Monte Carlo Simulations Performed in "Summary" Tab for Tariffs
#'
#' A dataset containing the information necessary to calculate the number of tariffs
#' used to generate the plots for the Summary tab of Numerical Simulations for Tariffs.
#'
#' @format A data frame with 24 rows and 3 variables
#' \describe{
#'   \item{Outcome}{Consumer Harm, Domestic Firm Benefit, Foreign Firm Harm, Industry Price Change, Net Domestic Harm, Net Total Harm, Domestic Firm Price Change, Foreign Firm Price Change}
#'   \item{Cnt}{number of tariffs simulated}
#'   \item{tariffThresh}{tariff threshold in percent (10--30)}
#' }
#' @references Taragin, C., & Loudermilk, M. (2019). Using measures of competitive harm for optimal screening of horizontal mergers. mimeo.\doi{10.13140/RG.2.2.30872.85760/1}.
"sumboxmktCnt_trade"
