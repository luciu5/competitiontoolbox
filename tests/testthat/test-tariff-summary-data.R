test_that("historical CES foreign prices reflect the tariff once in percent", {
  stored <- subset(competitiontoolbox::sumboxdata_trade,
                   Model == "Monopolistic Competition:CES" &
                     Outcome == "Foreign Firm Price Change")
  rates <- c(10L, 20L, 30L)
  expect_identical(stored$tariffThresh, rates)

  # Constant CES markups and costs imply that the consumer price of
  # a taxed product rises by a factor of 1 / (1 - tariff) from zero tariff.
  expected <- 100 * (1 / (1 - rates / 100) - 1)
  for (column in c("low_wisk", "pct25", "pct50", "pct75", "high_wisk")) {
    expect_equal(stored[[column]], expected)
  }
})
