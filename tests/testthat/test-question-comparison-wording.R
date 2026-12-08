test_that("a difference interval is described in words, with direction", {
  expect_identical(describeComparisonDifferenceInterval(3.8, 12), "from 3.80 to 12.00 higher")
  expect_identical(describeComparisonDifferenceInterval(-65.87, -57.14), "from 57.14 to 65.87 lower")
  expect_identical(describeComparisonDifferenceInterval(-2.1, 3.4), "from 2.10 lower to 3.40 higher")
})

test_that("the comparison answer names the settings instead of profile order", {
  data = data.frame(
    Y = c(12, 15, 9, 20, 22, 18, 25, 27),
    Group = factor(c("a", "a", "a", "a", "b", "b", "b", "b"))
  )
  model = stats::lm(Y ~ Group, data = data)
  payload = list(
    status = "ok",
    responseDescription = "mean_response",
    leftProfile = list(Group = "b"),
    rightProfile = list(Group = "a"),
    leftExpectedResponse = 23,
    rightExpectedResponse = 14,
    difference = -9,
    confidenceInterval = list(lwr = -14.2, upr = -3.8)
  )

  answer = buildDeterministicResearchQuestionComparisonAnswer(payload, model)

  expect_match(answer, "is 9.00 lower when Group is a than when Group is b", fixed = TRUE)
  expect_match(answer, "confidence interval for the difference from 3.80 to 14.20 lower", fixed = TRUE)
  expect_false(grepl("second profile|second-minus-first|units|-14", answer))
})

test_that("a factor-only linear model's difference label has no empty settings clause", {
  data = data.frame(
    Y = c(12, 15, 9, 20, 22, 18, 25, 27),
    Group = factor(c("a", "a", "a", "a", "b", "b", "b", "b"))
  )
  model = stats::lm(Y ~ Group, data = data)

  quantities = buildModelConfidenceIntervalData(model)$table$quantity

  expect_true("Difference in Y comparing Group = b with Group = a" %in% quantities)
  expect_false(any(grepl("when No other predictor", quantities, fixed = TRUE)))
})
