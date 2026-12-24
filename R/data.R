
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
#'   \item{Supply}{Pooled, bertrand, cournot, auction, bargaining}
#'   \item{Demand}{Pooled, log, logit, aids, ces, linear}
#'   \item{high_wisk}{upper boxplot whisker}
#'   \item{low_wisk}{lower boxplot whisker}
#'   \item{pct25}{25th percentile boxplot line}
#'   \item{pct50}{50th percentile boxplot line}
#'   \item{pct75}{75th percentile boxplot line}
#' }
#' @references \insertRef{screen2019}{competitiontoolbox}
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
#' @references \insertRef{screen2019}{competitiontoolbox}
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
#'   \item{Model}{cournot:log, cournot:linear, bertrand:aids, bertrand:logit, bertrand:ces, auction:logit, bargaining:logit}
#'   \item{Outcome}{Industry Price Change (percent), Merging Party Price Change (percent), Consumer Harm (dollars), Producer Benefit (dollars), Net Harm (dollars)}
#'   \item{Supply}{bertrand, cournot, auction, bargaining}
#'   \item{high_wisk}{upper boxplot whisker}
#'   \item{low_wisk}{lower boxplot whisker}
#'   \item{pct25}{25th percentile boxplot line}
#'   \item{pct50}{50th percentile boxplot line}
#'   \item{pct75}{75th percentile boxplot line}
#'   \item{shareOutThresh}{outside share threshold in percent (20--70) }
#' }
#' @references \insertRef{screen2019}{competitiontoolbox}
"sumboxdata"


#' Number of Monte Carlo Simulations Performed in "Summary" Tab for Horizontal Mergers
#'
#' A dataset containing the information necessary to calculate the number of merger
#' simulations used to generate the plots for the Summary tab of Numerical Simulations for Horizontal Mergers.
#'
#' @format A data frame with 30 rows and 3 variables
#' \describe{
#'   \item{Outcome}{Industry Price Change (percent), Merging Party Price Change (percent), Consumer Harm (dollars), Producer Benefit (dollars), Net Harm (dollars)}
#'   \item{Cnt}{number of horizontal merger simulations}
#'   \item{shareOutThresh}{outside share threshold in percent (20--70)}
#' }
#' @references \insertRef{screen2019}{competitiontoolbox}
"sumboxmktCnt"


#' Box Plot Statistics for "Summary" Tab for Tariffs
#'
#' Boxplot statistics by supply model, demand model, outcome and exact
#' post-tariff rate. Price changes are in percent relative to the pre-tariff
#' baseline. Welfare changes are in simulation monetary units.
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
#'   \item{tariffThresh}{exact post-tariff rate in percent (10, 20 or 30)}
#' }
#' @source Historical tariff study summaries imported from
#'   \code{moncombert/data/results.RData} by \code{data-raw/ctdata.R}.
#' @details The corresponding historical
#'   \href{https://github.com/oligopod/trade/blob/6bc5ca097b9f4b7420aac83775ad695d27ad7c00/R/summary-methods.R}{trade market summary}
#'   supplies price changes in percent and welfare in model monetary units.
#'   The original import multiplied every outcome by 100. The packaged
#'   whiskers and quartiles reverse that multiplier. The archived producer
#'   and simulation inputs were unavailable for rerunning the study, so the
#'   currency and market-size normalization remain unverified.
"sumboxdata_trade"


#' Number of Monte Carlo Simulations Performed in "Summary" Tab for Tariffs
#'
#' Counts of simulated cases with a recorded value for each outcome at each
#' exact post-tariff rate in the historical tariff study.
#'
#' @format A data frame with 24 rows and 3 variables
#' \describe{
#'   \item{Outcome}{Consumer Harm, Domestic Firm Benefit, Foreign Firm Harm, Industry Price Change, Net Domestic Harm, Net Total Harm, Domestic Firm Price Change, Foreign Firm Price Change}
#'   \item{Cnt}{number of simulated cases with a recorded outcome}
#'   \item{tariffThresh}{exact post-tariff rate in percent (10, 20 or 30)}
#' }
#' @source Historical tariff study summaries imported from
#'   \code{moncombert/data/results.RData} by \code{data-raw/ctdata.R}.
"sumboxmktCnt_trade"
