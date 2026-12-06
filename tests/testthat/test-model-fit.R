makeFitTestData = function() {
  n = 24
  data.frame(
    y = c(3.1, 4.0, 5.2, 4.8, 6.1, 7.3, 6.8, 8.2, 9.0, 8.7, 10.1, 11.4,
          3.6, 4.4, 5.0, 5.9, 6.3, 7.0, 7.7, 8.9, 9.4, 9.1, 10.6, 11.0),
    x = seq_len(n),
    grade = factor(
      rep(c("lo", "mid", "hi"), length.out = n),
      levels = c("lo", "mid", "hi"),
      ordered = TRUE
    ),
    site = rep(c("B", "A", "C", "C"), length.out = n),
    block = rep(c(2, 1, 3, 1, 2), length.out = n),
    stringsAsFactors = FALSE
  )
}

test_that("ordered factors use treatment contrasts with their first level as baseline", {
  result = fitWmfmModel(makeFitTestData(), y ~ x + grade, "lm")

  expect_true(result$ok)
  expect_identical(names(coef(result$model)), c("(Intercept)", "x", "grademid", "gradehi"))
  expect_identical(result$orderedFactorVariables, "grade")
})

test_that("runModel fits exactly the model the app fits", {
  data = makeFitTestData()
  formula = y ~ x + grade + site + block

  appFit = fitWmfmModel(data, formula, "lm", factorVariables = "block")
  cliFit = runModel(
    data = data,
    formula = formula,
    modelType = "lm",
    factorVariables = "block",
    generateExplanation = FALSE,
    printOutput = FALSE
  )
  cliModel = if (inherits(cliFit, "wmfmModel")) cliFit$model else cliFit

  expect_true(appFit$ok)
  expect_identical(names(coef(cliModel)), names(coef(appFit$model)))
  expect_equal(unname(coef(cliModel)), unname(coef(appFit$model)))
  expect_true(any(grepl("^block", names(coef(appFit$model)))))
})

test_that("the prepared data can be recovered from the model call", {
  result = fitWmfmModel(makeFitTestData(), y ~ log(x) + grade, "lm")

  recovered = eval(result$model$call$data, envir = environment(stats::formula(result$model)))

  expect_identical(recovered, result$data)
  expect_true("x" %in% names(recovered))
  expect_false(is.ordered(recovered$grade))
})

test_that("response preparation matches the app rules", {
  data = makeFitTestData()

  data$passed = factor(rep(c("no", "yes", "yes"), length.out = nrow(data)))
  linear = fitWmfmModel(data, passed ~ x, "lm")
  expect_true(linear$ok)
  expect_identical(sort(unique(linear$data$passed)), c(0, 1))
  expect_match(linear$notes, "recoded to numeric", fixed = TRUE)

  data$outcome = rep(c("fail", "pass", "pass"), length.out = nrow(data))
  logistic = fitWmfmModel(data, outcome ~ x, "logistic")
  expect_true(logistic$ok)
  expect_s3_class(logistic$model, "glm")

  data$success = rep(c(FALSE, TRUE, TRUE), length.out = nrow(data))
  logicalLogistic = fitWmfmModel(data, success ~ x, "logistic")
  expect_true(logicalLogistic$ok)
})

test_that("problems come back as errors instead of being signalled", {
  data = makeFitTestData()
  data$single = factor(rep("a", nrow(data)))
  data$count = c(1.5, seq_len(nrow(data) - 1))

  oneLevel = expect_no_error(fitWmfmModel(data, y ~ single, "lm"))
  expect_false(oneLevel$ok)
  expect_match(oneLevel$error, "only one level", fixed = TRUE)

  expect_match(fitWmfmModel(data, y ~ nope, "lm")$error, "Unknown variable(s): nope", fixed = TRUE)
  expect_match(fitWmfmModel(data, count ~ x, "poisson")$error, "non-negative integer", fixed = TRUE)
  expect_match(fitWmfmModel(data, y ~ x, "probit")$error, "Unknown model type", fixed = TRUE)

  data$a = data$x
  data$b = data$x
  data$c = data$x
  data$d = data$x
  tooMany = fitWmfmModel(data, y ~ x + a + b + c + d, "lm")
  expect_match(tooMany$error, "at most 4 covariates", fixed = TRUE)
})

test_that("fit warnings are returned, and runModel re-signals them", {
  separated = data.frame(y = c(0, 0, 0, 1, 1, 1), x = 1:6)

  result = expect_no_warning(fitWmfmModel(separated, y ~ x, "logistic"))
  expect_true(result$ok)
  expect_true(any(grepl("fitted probabilities numerically 0 or 1", result$warnings, fixed = TRUE)))

  expect_warning(
    runModel(separated, y ~ x, modelType = "logistic", generateExplanation = FALSE, printOutput = FALSE),
    "fitted probabilities numerically 0 or 1",
    fixed = TRUE
  )
})

test_that("runModel records adjustment variables and stops on fitting problems", {
  data = makeFitTestData()

  fit = runModel(
    data = data,
    formula = y ~ x + site,
    modelType = "lm",
    adjustmentVariables = c("site", "notInModel"),
    generateExplanation = FALSE,
    printOutput = FALSE
  )
  model = if (inherits(fit, "wmfmModel")) fit$model else fit
  expect_identical(attr(model, "wmfm_adjustment_variables"), "site")

  data$single = factor(rep("a", nrow(data)))
  expect_error(
    runModel(data, y ~ single, modelType = "lm", generateExplanation = FALSE, printOutput = FALSE),
    "only one level",
    fixed = TRUE
  )
})

test_that("a model with coefficients that can't be estimated is rejected with an explanation", {
  data = makeFitTestData()
  data$grade2 = data$grade

  aliased = expect_no_error(fitWmfmModel(data, y ~ grade + grade2, "lm"))
  expect_false(aliased$ok)
  expect_null(aliased$model)
  expect_match(aliased$error, "can't be estimated: grade2mid, grade2hi", fixed = TRUE)
  expect_match(aliased$error, "two variables always change together", fixed = TRUE)

  emptyCell = data.frame(
    y = c(2.1, 3.4, 4.0, 5.2, 2.6, 3.9, 4.4, 5.0),
    a = factor(c("p", "p", "q", "q", "p", "p", "q", "q")),
    b = factor(c("u", "v", "u", "u", "u", "v", "u", "u"))
  )
  interaction = fitWmfmModel(emptyCell, y ~ a * b, "lm")
  expect_false(interaction$ok)
  expect_match(interaction$error, "aq:bv", fixed = TRUE)

  expect_error(
    runModel(data, y ~ grade + grade2, modelType = "lm", generateExplanation = FALSE, printOutput = FALSE),
    "can't be estimated",
    fixed = TRUE
  )
})
