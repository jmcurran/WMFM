test_that("appended answers describe predictor settings in plain words", {
  expect_identical(
    formatPlainPredictorSettings(list(Attend = "Yes", Test = 15)),
    "Attend is Yes and Test is 15"
  )
  expect_identical(
    formatPlainPredictorSettings(list(A = "x", B = 2, C = "z")),
    "A is x, B is 2, and C is z"
  )
  expect_identical(formatPlainPredictorSettings(list(Test = 15)), "Test is 15")
})

test_that("comparison answers use plain wording rather than name = value", {
  model = lm(Y ~ Group, data = data.frame(Y = c(10, 12, 14, 20, 22, 24), Group = factor(rep(c("a", "b"), each = 3))))
  payload = list(
    status = "ok",
    responseDescription = "mean_response",
    leftProfile = list(Group = "b"),
    rightProfile = list(Group = "a"),
    leftExpectedResponse = 22,
    rightExpectedResponse = 12,
    difference = -10,
    confidenceInterval = list(lwr = -14, upr = -6)
  )

  answer = buildDeterministicResearchQuestionComparisonAnswer(payload, model)

  expect_match(answer, "^When Group is b, ")
  expect_match(answer, "When Group is a, it is 12.00", fixed = TRUE)
  expect_false(grepl(" = ", answer, fixed = TRUE))
})
