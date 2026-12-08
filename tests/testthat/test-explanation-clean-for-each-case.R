test_that("one-unit rewrites keep a mid-sentence 'for' in lower case", {
  out = postProcessExplanationText(
    "Additionally, for each one-unit increase in the test mark, the exam mark increases by 3.5."
  )

  expect_match(out, "Additionally, for each one-point increase in the test mark", fixed = TRUE)
  expect_false(grepl("For each", out, fixed = TRUE))
})

test_that("one-unit rewrites keep a sentence-initial 'For' capitalised", {
  out = postProcessGrammarCleanup(
    "For each an increase of one unit in the test mark, the exam mark rises."
  )

  expect_identical(out, "For each one-point increase in the test mark, the exam mark rises.")
})

test_that("the general one-unit rewrite handles both cases for any predictor", {
  lower = postProcessGrammarCleanup(
    "Also, for each an increase of one unit in Hours, the score rises."
  )
  upper = postProcessGrammarCleanup(
    "For each an increase of one unit in Hours, the score rises."
  )

  expect_identical(lower, "Also, for each one-unit increase in Hours, the score rises.")
  expect_identical(upper, "For each one-unit increase in Hours, the score rises.")
})
