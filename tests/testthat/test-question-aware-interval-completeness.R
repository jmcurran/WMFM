makeIntervalCompletenessCourseModel = function(question) {
  testthat::skip_if_not_installed("s20x")
  data("course.df", package = "s20x", envir = environment())
  fit = stats::lm(Exam ~ Attend + Test, data = course.df)
  applyModelQuestions(fit, researchQuestion = question, followupQuestion = "")$model
}

makeIntervalCompletenessOystersModel = function(question) {
  testthat::skip_if_not_installed("s20x")
  data("oysters.df", package = "s20x", envir = environment())
  fit = stats::glm(Oysters ~ Site, family = stats::poisson, data = oysters.df)
  applyModelQuestions(fit, researchQuestion = question, followupQuestion = "")$model
}

averageQuestion = "What is the average exam mark for students who attend class and get 15 in the test?"
individualQuestion = "If I attend class regularly and get 15/20 in the test, what will I get in the final exam?"

courseFit = function() {
  data("course.df", package = "s20x", envir = environment())
  stats::lm(Exam ~ Attend + Test, data = course.df)
}

test_that("written numbers agree with a value at the precision written", {
  expect_true(any(researchAnswerNumberMatches("about 65", 64.81)))
  expect_true(any(researchAnswerNumberMatches("about 64.8", 64.81)))
  expect_false(any(researchAnswerNumberMatches("about 64.9", 64.81)))
  # Rounded twice: 44.546 -> 44.55 -> 44.6.
  expect_true(any(researchAnswerNumberMatches("from 44.6", 44.546)))
  # Sign is carried by the wording.
  expect_true(any(researchAnswerNumberMatches("57.1 fewer", -57.14)))
  # Probabilities may be percentages.
  expect_true(any(researchAnswerNumberMatches("about 29%", 0.288)))
  expect_false(any(researchAnswerNumberMatches("about 29", 0.288)))
  # One-digit whole numbers do not stand in for a value.
  expect_false(any(researchAnswerNumberMatches("3 students", 3.4)))
  expect_true(any(researchAnswerNumberMatches("3 students", 3)))
})

test_that("an interval must have both bounds and the right type", {
  ci = list(lwr = 64.81, upr = 70.19)

  expect_true(sentenceStatesResearchAnswerInterval(
    "The mean is 67.5, with a 95% confidence interval from 64.8 to 70.2.", ci, "confidence"
  ))
  expect_false(sentenceStatesResearchAnswerInterval(
    "The mean is 67.5, with a 95% confidence interval up to 70.2.", ci, "confidence"
  ))
  expect_false(sentenceStatesResearchAnswerInterval(
    "The mean is 67.5, with a 95% prediction interval from 64.8 to 70.2.", ci, "confidence"
  ))
  expect_true(sentenceStatesResearchAnswerInterval(
    "For an individual, the 95% prediction interval is 64.8 to 70.2.", ci, "prediction"
  ))
})

test_that("an expected response stated without its interval gets WMFM's answer", {
  model = makeIntervalCompletenessCourseModel(averageQuestion)
  objective = attr(model, "wmfm_research_question_objective", exact = TRUE)
  expect_identical(objective$archetype, "expected_response")

  llmText = paste(
    "Test marks matter: for each extra mark the expected exam mark rises by about 3.5 (interval 3 to 4).",
    "To answer the research question, students who attend and get 15 in the test are expected, on average, to score about 67.5."
  )
  out = addDeterministicResearchQuestionAnswer(llmText, model)

  expect_match(out, "For the research question", fixed = TRUE)
  expect_match(out, "64.81 to 70.19", fixed = TRUE)
  # The ordinary sentence with a coefficient interval is kept.
  expect_match(out, "rises by about 3.5 (interval 3 to 4)", fixed = TRUE)
})

test_that("an expected response stated with its interval is left alone", {
  model = makeIntervalCompletenessCourseModel(averageQuestion)

  llmText = paste(
    "Students who attend and get 15 in the test have an expected exam mark of about 67.5,",
    "with a 95% confidence interval from 64.8 to 70.2."
  )
  out = addDeterministicResearchQuestionAnswer(llmText, model)

  expect_identical(out, llmText)
})

test_that("a wrong interval for the answer is removed and replaced", {
  model = makeIntervalCompletenessCourseModel(averageQuestion)

  wrongBounds = paste(
    "The model explains about 62% of the variation in exam marks.",
    "Students who attend and get 15 in the test have an expected exam mark of 67.5, with a 95% confidence interval from 60.1 to 74.9."
  )
  out = addDeterministicResearchQuestionAnswer(wrongBounds, model)
  expect_false(grepl("60.1", out, fixed = TRUE))
  expect_match(out, "about 62% of the variation", fixed = TRUE)
  expect_match(out, "64.81 to 70.19", fixed = TRUE)

  # A prediction interval given for the mean is the wrong type.
  pred = attr(applyModelQuestions(courseFit(), individualQuestion, "")$model,
              "wmfm_research_question_objective")$predictionPayload$predictionResult$predictionInterval
  wrongType = sprintf(
    "The average exam mark for these students is 67.5, with a 95%% prediction interval from %.1f to %.1f.",
    pred$lwr, pred$upr
  )
  out = addDeterministicResearchQuestionAnswer(wrongType, model)
  expect_false(grepl("prediction interval from", out, fixed = TRUE))
  expect_match(out, "64.81 to 70.19", fixed = TRUE)
})

test_that("an individual prediction needs its prediction interval", {
  model = makeIntervalCompletenessCourseModel(individualQuestion)
  objective = attr(model, "wmfm_research_question_objective", exact = TRUE)
  expect_identical(objective$archetype, "individual_prediction")
  prediction = objective$predictionPayload$predictionResult

  withPrediction = sprintf(
    "A student who attends and gets 15 is predicted to score about 67.5. The 95%% prediction interval for an individual student runs from about %.1f to %.1f.",
    prediction$predictionInterval$lwr, prediction$predictionInterval$upr
  )
  expect_identical(addDeterministicResearchQuestionAnswer(withPrediction, model), withPrediction)

  # Only the interval for the mean: the individual interval is missing.
  withConfidenceOnly = sprintf(
    "A student who attends and gets 15 is predicted to score about 67.5, with a 95%% confidence interval for the mean from %.1f to %.1f.",
    prediction$confidenceInterval$lwr, prediction$confidenceInterval$upr
  )
  out = addDeterministicResearchQuestionAnswer(withConfidenceOnly, model)
  expect_match(out, "with a 95% confidence interval for the mean from", fixed = TRUE)
  expect_match(out, "prediction interval for Exam is", fixed = TRUE)
})

test_that("a comparison needs both estimates and the interval for the difference", {
  model = makeIntervalCompletenessOystersModel(
    "How does the expected number of oysters at site PS1 compare with site GR?"
  )
  objective = attr(model, "wmfm_research_question_objective", exact = TRUE)
  expect_identical(objective$archetype, "compare_groups_or_profiles")
  payload = objective$answerPayload

  noInterval = sprintf(
    "The expected number of oysters is about %.0f at PS1 and about %.0f at GR, so PS1 has about %.1f more.",
    payload$leftExpectedResponse, payload$rightExpectedResponse, abs(payload$difference)
  )
  out = addDeterministicResearchQuestionAnswer(noInterval, model)
  expect_match(out, "confidence interval for the difference from 57.14 to 65.87 lower", fixed = TRUE)

  complete = sprintf(
    "%s The 95%% confidence interval for that difference is %.1f to %.1f.",
    noInterval, abs(payload$confidenceInterval$upr), abs(payload$confidenceInterval$lwr)
  )
  expect_identical(addDeterministicResearchQuestionAnswer(complete, model), complete)
})
