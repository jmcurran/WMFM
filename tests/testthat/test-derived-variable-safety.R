# Derived variables are typed into the app, so their expressions are checked
# before they are evaluated, and evaluated in a restricted environment.

derivedTestData = function() {
  data.frame(
    x = c(1, 4, 9, NA, 16),
    g = c("a", "b", "a", "b", "a"),
    log = 1:5
  )
}

derivedValue = function(txt, data = derivedTestData()) {
  res = addDerivedVariableToData(data, txt)
  expect_true(res$ok, info = paste(txt, res$msg))
  res$data[[res$name]]
}

derivedMessage = function(txt, data = derivedTestData()) {
  res = addDerivedVariableToData(data, txt)
  expect_false(res$ok, info = txt)
  expect_identical(res$data, data)
  res$msg
}

test_that("standardising a variable works, ignoring missing values", {
  x = derivedTestData()$x
  expected = (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

  expect_equal(derivedValue("z = (x - mean(x)) / sd(x)"), expected)
  expect_true(is.na(derivedValue("m = mean(x, na.rm = FALSE)")[[1]]))
})

test_that("comparisons, logical operators and quoted text can be used", {
  expect_identical(derivedValue("hi = ifelse(x > 5, 'high', 'low')"), c("low", "low", "high", NA, "high"))
  expect_identical(derivedValue("isA = g == \"a\""), c(TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_identical(derivedValue("both = x >= 4 & g != 'b'"), c(FALSE, FALSE, TRUE, FALSE, TRUE))
  expect_identical(derivedValue("inA = g %in% c('a')"), c(TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_equal(derivedValue("r = round(exp(x / 10), 2)"), round(exp(derivedTestData()$x / 10), 2))
  expect_identical(derivedValue("t = 1:nrow(data)"), 1:5)
})

test_that("a column with a function's name does not hide the function", {
  expect_equal(derivedValue("lx = log(x)"), log(derivedTestData()$x))
  expect_equal(derivedValue("ll = log(log)"), log(1:5))
})

test_that("code other than allowed functions is refused before it runs", {
  withr::local_envvar(WMFM_DERIVED_INJECTION = "")

  expect_match(derivedMessage("bad = Sys.setenv(WMFM_DERIVED_INJECTION = 'ran')"), "the function 'Sys.setenv()'", fixed = TRUE)
  expect_match(derivedMessage("bad = system('echo hi')"), "the function 'system()'", fixed = TRUE)
  expect_match(derivedMessage("bad = get('x')"), "the function 'get()'", fixed = TRUE)
  expect_match(derivedMessage("bad = eval(quote(1))"), "the function 'eval()'", fixed = TRUE)
  expect_match(derivedMessage("bad = data$x"), "can't use '$'", fixed = TRUE)
  expect_match(derivedMessage("bad = x[1]"), "can't use '['", fixed = TRUE)
  expect_match(derivedMessage("bad = x <- 3"), "can't use '<-'", fixed = TRUE)
  expect_match(derivedMessage("bad = a = 3"), "can't use '='", fixed = TRUE)
  expect_match(derivedMessage("bad = (function() 1)()"), "can't use", fixed = TRUE)
  expect_match(derivedMessage("bad = zz + 1"), "Unknown variable(s): zz", fixed = TRUE)

  expect_identical(Sys.getenv("WMFM_DERIVED_INJECTION"), "")
})

test_that("the evaluation environment reaches nothing outside the allowlist", {
  env = makeSafeEvalEnv(derivedTestData())

  expect_identical(parent.env(parent.env(env)), emptyenv())
  expect_setequal(
    ls(parent.env(env), all.names = TRUE),
    c(names(wmfmDerivedVariableFunctions()), "pi")
  )
  expect_error(eval(quote(system("echo hi")), env), "could not find function")
})

test_that("the downloaded script computes derived variables as the app does", {
  data = derivedTestData()
  analysisData = data

  for (txt in c("(x - mean(x)) / sd(x)", "1:nrow(data)", "arcsin(sqrt(x / 20))", "ifelse(x > median(x), 1, 0)")) {
    appValue = derivedValue(paste("v =", txt), data)
    scriptRhs = renderDerivedVariableScriptRhs(txt, "analysisData")
    scriptValue = eval(str2lang(paste0("with(analysisData, ", scriptRhs, ")")))
    expect_equal(scriptValue, appValue, info = txt)
  }

  expect_identical(
    renderDerivedVariableScriptRhs("mean(x, na.rm = FALSE)", "analysisData"),
    "mean(x, na.rm = FALSE)"
  )
})
