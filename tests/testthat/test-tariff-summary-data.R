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

test_that("model ordering scores use the same monetary units as consumer harm", {
  stored <- competitiontoolbox::sumboxdata_trade
  harm <- stored$Outcome == "Consumer Harm"
  scores <- attr(stored$Model, "scores")
  expected <- tapply(-stored$pct50[harm], stored$Model[harm], min)
  expect_equal(as.numeric(scores[levels(stored$Model)]), as.numeric(expected))

  # The historical import stored this median as 9.018055025657835
  # after its blanket multiplication by 100.
  ces <- stored$Model == "Monopolistic Competition:CES" & stored$tariffThresh == 20L
  expect_equal(stored$pct50[harm & ces], 9.018055025657835 / 100)
})
