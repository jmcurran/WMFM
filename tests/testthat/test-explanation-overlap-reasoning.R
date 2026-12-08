test_that("a joined clause reasoning from interval separation is removed, keeping the comparison", {
  text = paste(
    "The expected number at the first site is about 61.5 higher than at the second,",
    "and the intervals for both sites stay well apart in size."
  )

  expect_identical(
    removeIntervalOverlapReasoning(text),
    "The expected number at the first site is about 61.5 higher than at the second."
  )
})

test_that("a sentence that only reasons from overlap is removed", {
  text = paste(
    "Group B has a higher mean than group A.",
    "Because the two confidence intervals do not overlap, the groups clearly differ.",
    "The model explains 40% of the variation."
  )

  expect_identical(
    removeIntervalOverlapReasoning(text),
    "Group B has a higher mean than group A. The model explains 40% of the variation."
  )

  overlapping = "The intervals for the two groups overlap, so there is no difference."
  expect_identical(removeIntervalOverlapReasoning(overlapping), "")
})

test_that("ordinary sentences about intervals or overlap are kept", {
  text = paste0(
    "The ratio is 2.9, with a 95% confidence interval from 2.7 to 3.1, so the interval lies well above 1. ",
    "Heavier and lighter cars overlap in horsepower. ",
    "The interval for the difference runs from 3.8 to 12.",
    "\n\n",
    "A second paragraph stays separate."
  )

  expect_identical(removeIntervalOverlapReasoning(text), text)
  expect_identical(removeIntervalOverlapReasoning(""), "")
})

test_that("the language-model text is filtered before WMFM adds its own text", {
  chat = new.env()
  chat$chat = function(prompt) {
    "Group b has more counts than group a, and the intervals do not overlap."
  }
  set.seed(1)
  data = data.frame(group = factor(rep(c("a", "b"), each = 30)))
  data$count = stats::rpois(60, ifelse(data$group == "a", 5, 9))
  fit = stats::glm(count ~ group, family = stats::poisson, data = data)

  out = lmExplanation(fit, chat = chat, useCache = FALSE)

  expect_match(out, "^Group b has more counts than group a\\.")
  expect_false(grepl("overlap", out, fixed = TRUE))
})
