# Every bundled example's research question is a general question about the
# model ("Does the expected number of oysters appear to differ between the
# study sites?", "Can we predict the price of diamonds on the basis of
# weight?"). None of them states predictor values, so none should be treated
# as a request for a fitted value that the student has to complete.

test_that("no bundled example's research question asks the student for predictor values", {
  # Fits every bundled example, so it is left out of CRAN's timed checks.
  skip_on_cran()
  examples = listWMFMExamples()
  examples = if (is.data.frame(examples)) examples$name else examples
  checked = 0L

  for (exampleName in examples) {
    info = loadExampleSpec(exampleName)
    question = trimws(info$researchQuestion %||% "")
    if (!nzchar(question) || !is.data.frame(info$data)) {
      next
    }

    model = suppressWarnings(runModel(
      data = info$data,
      formula = stats::as.formula(info$spec$formula),
      modelType = info$spec$modelType,
      generateExplanation = FALSE,
      printOutput = FALSE
    ))$model
    objective = buildResearchQuestionObjective(model, question)
    predictors = names(stats::model.frame(model))[-1]

    expect_identical(objective$route, "model_answer", label = paste(exampleName, "route"))
    expect_length(intersect(objective$unsupportedOrMissing, predictors), 0)
    checked = checked + 1L
  }

  expect_gt(checked, 20)
})

test_that("questions about how the response changes are not requests for a fitted value", {
  model = stats::lm(mpg ~ wt + hp, data = mtcars)

  for (question in c(
    "Do heavier cars and cars with more horsepower tend to have lower fuel efficiency, on average?",
    "How does the expected fuel efficiency change as weight increases?",
    "Can we predict fuel efficiency on the basis of weight and horsepower?",
    "Does the expected fuel efficiency differ between heavy and light cars?",
    "How is the expected fuel efficiency related to weight?"
  )) {
    objective = buildResearchQuestionObjective(model, question)
    expect_false(objective$archetype %in% c("expected_response", "individual_prediction"), label = question)
    expect_identical(objective$route, "model_answer", label = question)
  }

  # A question that gives values, or is about the asker, still gets a prediction.
  stated = buildResearchQuestionObjective(model, "Can we predict the fuel efficiency of a car with wt of 3 and hp of 120?")
  expect_true(stated$archetype %in% c("expected_response", "individual_prediction"))
})

test_that("two groups compared with 'compare with' are split into two profiles", {
  data = data.frame(
    Count = c(3, 5, 4, 6, 12, 14, 11, 13, 7, 8, 6, 9),
    Site = factor(rep(c("A", "B", "C"), each = 4))
  )
  model = stats::glm(Count ~ Site, family = stats::poisson, data = data)

  objective = buildResearchQuestionObjective(model, "How does the expected count at site B compare with site A?")
  expect_identical(objective$archetype, "compare_groups_or_profiles")
  expect_identical(objective$answerPayload$status, "ok")
})
