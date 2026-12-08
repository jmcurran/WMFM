test_that("a Poisson factor gets an expected-count ratio for each level against the first", {
  testthat::skip_if_not_installed("s20x")
  data("oysters.df", package = "s20x", envir = environment())
  fit = stats::glm(Oysters ~ Site, family = stats::poisson, data = oysters.df)

  table = buildModelConfidenceIntervalData(fit)$table
  ratios = table[table$ciSection %in% "effect", , drop = FALSE]

  levs = levels(stats::model.frame(fit)$Site)
  expect_identical(nrow(ratios), length(levs) - 1L)
  expect_true(all(ratios$scale %in% "E(Y) multiplier"))

  for (lvl in levs[-1]) {
    row = ratios[grepl(paste0("Site = ", lvl, " with Site = ", levs[1]), ratios$quantity, fixed = TRUE), ]
    expect_identical(nrow(row), 1L)
    expect_equal(row$estimate, unname(exp(stats::coef(fit)[[paste0("Site", lvl)]])), tolerance = 1e-3)
    expect_lt(row$lower, row$estimate)
    expect_gt(row$upper, row$estimate)
  }

  # The ratio is the ratio of the expected counts in the table.
  fitted = table[table$ciSection %in% "baseline", , drop = FALSE]
  first = fitted$estimate[grepl(paste0("Site = ", levs[1], "$"), fitted$quantity)]
  second = fitted$estimate[grepl(paste0("Site = ", levs[2], "$"), fitted$quantity)]
  expect_equal(ratios$estimate[[1]], second / first, tolerance = 1e-3)
})

test_that("the ratio holds other predictors fixed and reaches the prompt", {
  set.seed(20261208)
  data = data.frame(
    group = factor(rep(c("control", "treated"), each = 30)),
    dose = rep(seq(1, 3, length.out = 30), 2)
  )
  data$count = stats::rpois(60, exp(1 + 0.6 * (data$group == "treated") + 0.2 * data$dose))
  fit = stats::glm(count ~ group + dose, family = stats::poisson, data = data)

  table = buildModelConfidenceIntervalData(fit)$table
  ratio = table[grepl("ratio comparing group = treated with group = control", table$quantity, fixed = TRUE), ]

  expect_identical(nrow(ratio), 1L)
  expect_equal(ratio$estimate, unname(exp(stats::coef(fit)[["grouptreated"]])), tolerance = 1e-3)

  prompt = buildFormattedPromptQuantityBlock(fit)
  expect_match(prompt, "Effects and comparisons:", fixed = TRUE)
  expect_match(prompt, "ratio comparing group = treated with group = control", fixed = TRUE)
})

test_that("linear and logistic factor rows are unchanged", {
  cars = mtcars
  cars$amFactor = factor(cars$am, labels = c("automatic", "manual"))
  cars$vsFactor = factor(cars$vs, labels = c("V", "straight"))
  fitLm = stats::lm(mpg ~ amFactor, data = cars)
  fitLogit = stats::glm(am ~ vsFactor, family = stats::binomial, data = cars)

  lmQuantities = buildModelConfidenceIntervalData(fitLm)$table$quantity
  logitQuantities = buildModelConfidenceIntervalData(fitLogit)$table$quantity

  expect_false(any(grepl("ratio comparing", lmQuantities, fixed = TRUE)))
  expect_true(any(grepl("Difference in mpg", lmQuantities, fixed = TRUE)))
  expect_false(any(grepl("E[am] ratio", logitQuantities, fixed = TRUE)))
  expect_true(any(grepl("odds ratio comparing", logitQuantities, fixed = TRUE)))
})
