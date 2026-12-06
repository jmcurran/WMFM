formulaTestNames = c("y", "x", "g", "price", "carat", "cut", "Exam", "Attend", "Test", "Gender")

test_that("ordinary teaching formulas are accepted", {
  formulas = c(
    "Exam ~ Attend * Gender + Test",
    "Exam ~ 1",
    "y ~ x + g + x:g",
    "log(price) ~ log(carat) + cut",
    "y ~ I(x^2) + sqrt(x) + log10(x) + log1p(x) + exp(x)",
    "y ~ poly(x, 2)",
    "y ~ factor(g) - 1",
    "y ~ (x + g)^2"
  )

  for (text in formulas) {
    result = parseWmfmFormulaText(text, formulaTestNames)
    expect_true(result$ok, info = text)
    expect_s3_class(result$formula, "formula")
    expect_identical(deparse(result$formula), deparse(stats::as.formula(text)), info = text)
  }
})

test_that("the formula gets the requested environment", {
  env = new.env()
  result = parseWmfmFormulaText("y ~ x", formulaTestNames, env = env)

  expect_identical(environment(result$formula), env)
})

test_that("code in the formula text is never run", {
  Sys.unsetenv("WMFM_FORMULA_INJECTION_TEST")
  withr::defer(Sys.unsetenv("WMFM_FORMULA_INJECTION_TEST"))

  payloads = c(
    "{Sys.setenv(WMFM_FORMULA_INJECTION_TEST = 'ran'); y ~ x}",
    "y ~ x + I(Sys.setenv(WMFM_FORMULA_INJECTION_TEST = 'ran'))",
    "y ~ x + base::system('echo injected')",
    "y ~ x + get('system')('echo injected')",
    "y ~ eval(parse(text = 'x'))",
    "y ~ log(x, base = Sys.setenv(WMFM_FORMULA_INJECTION_TEST = 'ran'))",
    "Sys.setenv(WMFM_FORMULA_INJECTION_TEST = 'ran')"
  )

  for (text in payloads) {
    result = parseWmfmFormulaText(text, formulaTestNames)
    expect_false(result$ok, info = text)
    expect_null(result$formula)
  }

  expect_identical(Sys.getenv("WMFM_FORMULA_INJECTION_TEST"), "")
})

test_that("rejected formulas get messages a student can act on", {
  unknown = parseWmfmFormulaText("y ~ x + weight", formulaTestNames)
  expect_identical(unknown$msg, "Unknown variable(s): weight")

  badFunction = parseWmfmFormulaText("y ~ x + system('ls')", formulaTestNames)
  expect_match(badFunction$msg, "can't use the function 'system()'", fixed = TRUE)
  expect_match(badFunction$msg, "log()", fixed = TRUE)

  dot = parseWmfmFormulaText("y ~ .", formulaTestNames)
  expect_match(dot$msg, "list the predictors by name", fixed = TRUE)

  expect_match(parseWmfmFormulaText("~ x", formulaTestNames)$msg, "needs a response", fixed = TRUE)
  expect_match(parseWmfmFormulaText("y ~ (x", formulaTestNames)$msg, "not syntactically valid", fixed = TRUE)
  expect_match(parseWmfmFormulaText("  ", formulaTestNames)$msg, "Enter a model formula", fixed = TRUE)
})

test_that("derived-response substitution parses without evaluating", {
  Sys.unsetenv("WMFM_FORMULA_INJECTION_TEST")
  withr::defer(Sys.unsetenv("WMFM_FORMULA_INJECTION_TEST"))

  substituteDerivedResponseInFormula(
    formulaText = "{Sys.setenv(WMFM_FORMULA_INJECTION_TEST = 'ran'); y ~ x}",
    responseVar = "logY",
    variableTransformations = list(logY = list(variable = "logY"))
  )

  expect_identical(Sys.getenv("WMFM_FORMULA_INJECTION_TEST"), "")
  expect_identical(
    substituteDerivedResponseInFormula(
      formulaText = "y ~ x + g",
      responseVar = "logY",
      variableTransformations = list(logY = list(variable = "logY"))
    ),
    "logY ~ x + g"
  )
})
