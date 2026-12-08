test_that("substantially over-dispersed counts get a note on the intervals", {
  testthat::skip_if_not_installed("s20x")
  data("oysters.df", package = "s20x", envir = environment())
  fit = stats::glm(Oysters ~ Site, family = stats::poisson, data = oysters.df)

  check = assessPoissonOverdispersion(fit)
  expect_true(check$overdispersed)
  expect_equal(check$deviance, fit$deviance)
  expect_equal(check$df, fit$df.residual)

  note = buildPoissonOverdispersionNote(fit)
  expect_match(note, "vary more than this model assumes", fixed = TRUE)
  expect_match(note, paste0("residual deviance is ", round(fit$deviance)), fixed = TRUE)
  expect_match(note, paste0("on ", fit$df.residual, " degrees of freedom"), fixed = TRUE)
  expect_match(note, "too narrow", fixed = TRUE)
  # It states the limitation; it does not prescribe another model.
  expect_false(grepl("quasi|negative binomial|instead", note, ignore.case = TRUE))
})

test_that("counts that fit a Poisson model get no note", {
  set.seed(20261208)
  data = data.frame(group = factor(rep(c("a", "b", "c"), each = 40)))
  data$count = stats::rpois(nrow(data), c(a = 5, b = 9, c = 14)[as.character(data$group)])
  fit = stats::glm(count ~ group, family = stats::poisson, data = data)

  expect_false(assessPoissonOverdispersion(fit)$overdispersed)
  expect_identical(buildPoissonOverdispersionNote(fit), "")
})

test_that("slight extra variation in a large data set is not flagged", {
  set.seed(20261208)
  n = 20000
  x = stats::runif(n)
  # Negative binomial with a large size: variance only a little above the mean.
  count = stats::rnbinom(n, mu = exp(1.5 + x), size = 40)
  fit = stats::glm(count ~ x, family = stats::poisson)

  check = assessPoissonOverdispersion(fit)
  expect_lt(check$pValue, 0.05)
  expect_lt(check$ratio, 1.5)
  expect_false(check$overdispersed)
})

test_that("models that are not Poisson get no note", {
  expect_null(assessPoissonOverdispersion(stats::lm(mpg ~ wt, data = mtcars)))
  expect_identical(
    buildPoissonOverdispersionNote(stats::glm(am ~ wt, family = stats::binomial, data = mtcars)),
    ""
  )
})

test_that("the note follows the model explanation", {
  testthat::skip_if_not_installed("s20x")
  data("oysters.df", package = "s20x", envir = environment())
  fit = stats::glm(Oysters ~ Site, family = stats::poisson, data = oysters.df)

  chat = new.env()
  chat$chat = function(prompt) "The expected number of oysters differs between the sites."

  out = lmExplanation(fit, chat = chat, useCache = FALSE)

  expect_match(out, "^The expected number of oysters differs between the sites\\.")
  expect_match(out, "\n\nThe counts of Oysters vary more than this model assumes", fixed = TRUE)
})
