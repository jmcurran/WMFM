test_that("ordered factors become nominal factors", {
  orderedValue = ordered(c("Fair", "Good", "Very Good"))

  result = coerceWmfmFactor(orderedValue)

  expect_true(is.factor(result))
  expect_false(is.ordered(result))
  expect_identical(as.character(result), as.character(orderedValue))
  expect_equal(
    unname(contrasts(result)),
    unname(contr.treatment(nlevels(result)))
  )
})

test_that("ordinary factors retain their level order", {
  factorValue = factor(c("B", "A", "B"), levels = c("B", "A"))

  result = coerceWmfmFactor(factorValue)

  expect_identical(result, factorValue)
})

test_that("ordered factors keep their level order, so the first level stays the baseline", {
  orderedValue = factor(
    c("lo", "mid", "hi", "lo"),
    levels = c("lo", "mid", "hi"),
    ordered = TRUE
  )

  result = coerceWmfmFactor(orderedValue)

  expect_false(is.ordered(result))
  expect_identical(levels(result), c("lo", "mid", "hi"))
  expect_identical(as.character(result), as.character(orderedValue))

  fit = lm(y ~ g, data = data.frame(y = c(1, 2, 3, 4), g = result))
  expect_identical(names(coef(fit)), c("(Intercept)", "gmid", "ghi"))
})
