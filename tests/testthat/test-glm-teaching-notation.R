test_that("buildGlmTeachingNotation returns outcome-aware binomial labels", {
  df = data.frame(
    pass = factor(c("Fail", "Fail", "Pass", "Pass", "Pass", "Fail")),
    x = c(0, 1, 0, 1, 2, 2)
  )

  model = glm(pass ~ x, data = df, family = binomial(link = "logit"))

  out = buildGlmTeachingNotation(model)

  expect_identical(out$probabilitySuccess, "Pr(pass = \"Pass\")")
  expect_identical(out$probabilityFailure, "Pr(pass = \"Fail\")")
  expect_identical(out$oddsSuccess, "Odds(pass = \"Pass\" vs pass = \"Fail\")")
  expect_identical(out$oddsFailure, "Odds(pass = \"Fail\" vs pass = \"Pass\")")
  expect_identical(out$logitSuccess, "logit(Pr(pass = \"Pass\"))")
})


test_that("makeMeanEquation shows odds and probabilities for binomial GLMs", {
  df = data.frame(
    pass = factor(c("Fail", "Fail", "Pass", "Pass", "Pass", "Fail")),
    x = c(0, 1, 0, 1, 2, 2)
  )

  model = glm(pass ~ x, data = df, family = binomial(link = "logit"))
  oneRow = data.frame(x = 1)

  out = makeMeanEquation(model, oneRowDf = oneRow, label = "Case")

  expect_match(out, 'logit\\(Pr\\(pass = "Pass"\\)\\)')
  expect_match(out, 'Odds\\(pass = "Pass" vs pass = "Fail"\\)')
  expect_match(out, 'Pr\\(pass = "Pass"\\)')
  expect_match(out, 'Odds\\(pass = "Fail" vs pass = "Pass"\\)')
  expect_match(out, 'Pr\\(pass = "Fail"\\)')
})


test_that("buildModelConfidenceIntervalData uses E(Y) notation for Poisson GLMs", {
  df = data.frame(
    y = c(1, 2, 2, 3, 4, 5, 6, 7),
    group = factor(rep(c("A", "B"), each = 4)),
    x = c(0, 1, 2, 3, 0, 1, 2, 3)
  )

  model = glm(y ~ group + x, data = df, family = poisson(link = "log"))

  out = buildModelConfidenceIntervalData(model, numericReference = "zero")

  expect_true(any(grepl("^E\\[y\\] when group = ", out$table$quantity)))
  expect_true(any(grepl("^E\\[y\\] multiplier for a 1-unit increase in x$", out$table$quantity)))
})


test_that("binomial notation treats 1 as success for a 0/1 response whatever the row order", {
  df = data.frame(
    y = c(1, 0, 1, 0, 0, 1, 1, 0, 1, 0),
    x = c(1.0, 3.2, 1.5, 2.9, 3.8, 2.4, 1.1, 2.6, 2.0, 3.1)
  )
  reordered = df[order(df$y), ]

  for (data in list(df, reordered)) {
    model = suppressWarnings(glm(y ~ x, data = data, family = binomial()))
    out = buildGlmTeachingNotation(model)

    expect_identical(out$successLevel, "1")
    expect_identical(out$failureLevel, "0")
    expect_identical(out$probabilitySuccess, "Pr(y = \"1\")")
    expect_identical(out$oddsSuccess, "Odds(y = \"1\" vs y = \"0\")")
  }
})


test_that("binomial notation treats TRUE as success for a logical response", {
  df = data.frame(
    y = c(TRUE, FALSE, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE),
    x = c(1.0, 3.2, 1.5, 2.9, 3.8, 2.4, 2.6, 1.1)
  )
  model = suppressWarnings(glm(y ~ x, data = df, family = binomial()))
  out = buildGlmTeachingNotation(model)

  expect_identical(out$successLevel, "TRUE")
  expect_identical(out$failureLevel, "FALSE")
})


test_that("binomial notation keeps factor level order whatever the row order", {
  df = data.frame(
    pass = factor(c("Pass", "Fail", "Pass", "Fail", "Fail", "Pass", "Pass", "Fail"),
      levels = c("Fail", "Pass")),
    x = c(1.0, 3.2, 1.5, 2.9, 3.8, 2.4, 2.6, 1.1)
  )
  model = suppressWarnings(glm(pass ~ x, data = df, family = binomial()))
  out = buildGlmTeachingNotation(model)

  expect_identical(out$successLevel, "Pass")
  expect_identical(out$failureLevel, "Fail")
})


test_that("labelled fitted probabilities match predict() for a 0/1 response in any row order", {
  df = data.frame(
    y = c(1, 0, 1, 0, 0, 1, 1, 0, 1, 0, 1, 0),
    x = c(1.0, 3.2, 1.5, 2.9, 3.8, 2.4, 1.1, 2.6, 2.0, 3.1, 2.7, 1.8)
  )
  reordered = df[order(df$y), ]

  tables = lapply(list(df, reordered), function(data) {
    model = suppressWarnings(glm(y ~ x, data = data, family = binomial()))
    table = buildModelConfidenceIntervalData(model)$table
    expected = unname(stats::predict(model, newdata = data.frame(x = mean(data$x)), type = "response"))
    successRow = table[table$quantity == "Pr(y = \"1\") at base settings", ]

    expect_equal(nrow(successRow), 1L)
    expect_equal(successRow$estimate, expected, tolerance = 1e-3)

    effectRow = table[table$ciSection == "effect", ]
    expect_match(effectRow$quantity, "Odds(y = \"1\" vs y = \"0\") multiplier", fixed = TRUE)
    expect_equal(effectRow$estimate, unname(exp(stats::coef(model)[["x"]])), tolerance = 1e-2)
    table[, c("quantity", "estimate", "lower", "upper")]
  })

  expect_equal(tables[[1]], tables[[2]], ignore_attr = TRUE)
})
