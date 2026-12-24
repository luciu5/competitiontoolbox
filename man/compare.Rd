\name{compare}
\alias{compare}
\title{Compare saved simulations}
\description{Use \code{\link[antitrust]{compare}} on named solved objects in R.
In the app, use Save for comparison below the equilibrium checks, then open
Compare. Saved runs remain in this session until cleared. Export the underlying
table with Download CSV.}
\usage{
compare(..., outcomes = c("price", "quantity", "profit", "consumer_welfare",
  "government_revenue"), market = TRUE, reference = c("auto", "initial",
  "previous", "final"), tier = NULL, scenario = NULL,
  index = c("paasche", "laspeyres"), from = NULL, to = NULL)
}
\arguments{
\item{...}{A solved result or path, named results, or a named list.}
\item{outcomes}{Any subset of the defaults, or product-level \code{"margin"}.}
\item{market}{Aggregate within market and tier. FALSE keeps products.}
\item{reference}{Use final predictions, changes from each object's initial state,
or changes from the preceding step. Auto selects final for multiple objects and initial otherwise.}
\item{tier}{Optional tier identifier.}
\item{scenario}{One label or a named character vector indexed by input names.}
\item{index}{For changes, weight both prices by target or reference quantities respectively.}
\item{from,to}{Optional reference and target integers or unique step labels instead of reference. Zero is initial.}
}
\details{The default report for multiple results shows final predictions.
Market prices use each result's final quantity weights. Consumer welfare is
a change against the corresponding initial market. Choose changes from the
initial market to compare each simulation with its own starting point.}
\value{A data frame with one row per outcome, entity and comparison.
See \code{\link[antitrust]{compare}} for the full column definitions.}
\examples{
fit <- antitrust::specify("logit", "bertrand", prices = c(2, 2.2, 2.4),
  ownerPre = c("A", "B", "C"), insideSize = 100,
  parameters = list(alpha = -1.5, meanval = c(3, 2.5, 2)))
deal <- antitrust::counterfactual(ownership = c(Prod2 = "A"))
result <- antitrust::simulate(fit, deal)
compare(result, reference = "initial")
}
