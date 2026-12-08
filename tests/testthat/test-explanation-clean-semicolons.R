test_that("semicolons between clauses become sentences that start with a capital", {
  out = postProcessLongSentencePatterns(
    "Attenders score higher; this suggests a real advantage; the interval is 3 to 4."
  )

  expect_identical(
    out,
    "Attenders score higher. This suggests a real advantage. The interval is 3 to 4."
  )
  expect_false(grepl("\\. [a-z]", out))
})

test_that("a semicolon inside parentheses is left alone", {
  text = paste(
    "Add Test (from 6 to 20 in these data; for example, \"test of 12\")",
    "in your own words."
  )

  expect_identical(postProcessLongSentencePatterns(text), text)
})

test_that("a semicolon after a closing parenthesis still splits the sentence", {
  expect_identical(
    postProcessLongSentencePatterns("The estimate is 8 (95% CI 3.8 to 12); test marks matter too."),
    "The estimate is 8 (95% CI 3.8 to 12). Test marks matter too."
  )
})

test_that("the full clean-up keeps WMFM's predictor-value note intact", {
  note = paste(
    "To give a prediction, add Test (from 6 to 20 in these data; for example,",
    "\"test of 12\") to the question in your own words."
  )

  out = postProcessExplanationText(note)

  expect_match(out, "in these data; for example", fixed = TRUE)
  expect_false(grepl("\\. [a-z]", out))
})
