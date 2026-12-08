test_that("glm intervals use the normal quantile and lm intervals the t quantile", {
  fitLm = stats::lm(mpg ~ wt, data = mtcars)
  fitGlm = stats::glm(am ~ wt, family = stats::binomial, data = mtcars)

  expect_equal(getConfidenceIntervalCriticalValue(fitLm, 0.95), stats::qt(0.975, fitLm$df.residual))
  expect_equal(getConfidenceIntervalCriticalValue(fitGlm, 0.95), stats::qnorm(0.975))
})

test_that("a Poisson factor ratio matches the Wald interval", {
  set.seed(20261208)
  data = data.frame(group = factor(rep(c("a", "b", "c"), each = 12)))
  data$count = stats::rpois(nrow(data), c(a = 4, b = 7, c = 11)[as.character(data$group)])
  fit = stats::glm(count ~ group, family = stats::poisson, data = data)

  table = buildModelConfidenceIntervalData(fit)$table
  ratio = table[grepl("ratio comparing group = c with group = a", table$quantity, fixed = TRUE), ]
  wald = exp(stats::confint.default(fit)["groupc", ])

  expect_equal(c(ratio$lower, ratio$upper), unname(wald), tolerance = 1e-3)
})

test_that("a logistic odds multiplier matches the Wald interval", {
  fit = stats::glm(am ~ wt, family = stats::binomial, data = mtcars)

  table = buildModelConfidenceIntervalData(fit)$table
  multiplier = table[table$scale %in% "odds multiplier", ]
  wald = exp(stats::confint.default(fit)["wt", ])

  expect_identical(nrow(multiplier), 1L)
  # The table is rounded to three decimal places.
  expect_equal(c(multiplier$lower, multiplier$upper), round(unname(wald), 3))
})

test_that("linear-model intervals still match confint()", {
  fit = stats::lm(mpg ~ wt, data = mtcars)

  table = buildModelConfidenceIntervalData(fit)$table
  slope = table[grepl("for a 1-unit increase in wt", table$quantity, fixed = TRUE), ]

  expect_equal(c(slope$lower, slope$upper), unname(stats::confint(fit)["wt", ]), tolerance = 1e-3)
})
