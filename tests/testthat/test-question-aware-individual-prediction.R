testthat::test_that("individual-prediction research questions ask for the full explanation, then the answer", {
  data = data.frame(
    Exam = c(42, 58, 81, 86, 35, 72, 68, 77),
    Test = c(9, 13, 15, 19, 8, 13, 14, 16),
    Attend = factor(c("No", "Yes", "Yes", "Yes", "No", "Yes", "No", "Yes"))
  )
  model = stats::lm(Exam ~ Attend + Test, data = data)
  question = "What exam mark would I get if Attend = Yes and Test = 15?"
  attr(model, "wmfm_research_question") = question
  attr(model, "wmfm_research_question_objective") = buildResearchQuestionObjective(model, question)

  block = buildQuestionAwareExplanationPromptBlock(model)

  testthat::expect_match(block, "Primary task: explain the model, then answer the student's individual-prediction research question", fixed = TRUE)
  testthat::expect_match(block, "Write the full explanation of the model first", fixed = TRUE)
  testthat::expect_match(block, "final paragraph", fixed = TRUE)
  testthat::expect_match(block, "individual prediction interval", fixed = TRUE)
})

testthat::test_that("the deterministic prediction is added after an explanation that leaves it out", {
  data = data.frame(
    Exam = c(42, 58, 81, 86, 35, 72, 68, 77),
    Test = c(9, 13, 15, 19, 8, 13, 14, 16),
    Attend = factor(c("No", "Yes", "Yes", "Yes", "No", "Yes", "No", "Yes"))
  )
  model = stats::lm(Exam ~ Attend + Test, data = data)
  question = "What exam mark would I get if Attend = Yes and Test = 15?"
  attr(model, "wmfm_research_question_objective") = buildResearchQuestionObjective(model, question)

  out = addDeterministicResearchQuestionAnswer(
    explanation = "Attendance and test marks are associated with the exam result.",
    model = model
  )

  testthat::expect_match(out, "^Attendance and test marks")
  testthat::expect_match(out, "For the research question, using", fixed = TRUE)
  testthat::expect_match(out, "95% prediction interval", fixed = TRUE)
})

testthat::test_that("an explanation that already gives the prediction and its interval is kept as it is", {
  data = data.frame(
    Exam = c(42, 58, 81, 86, 35, 72, 68, 77),
    Test = c(9, 13, 15, 19, 8, 13, 14, 16),
    Attend = factor(c("No", "Yes", "Yes", "Yes", "No", "Yes", "No", "Yes"))
  )
  model = stats::lm(Exam ~ Attend + Test, data = data)
  question = "What exam mark would I get if I attend and got 15 out of 20 in the test?"
  objective = buildResearchQuestionObjective(model, question)
  attr(model, "wmfm_research_question_objective") = objective
  prediction = objective$predictionPayload$predictionResult
  fitted = prediction$fittedPrediction

  estimateOnly = paste0(
    "Attendance and the test mark both matter. A student who attends and scores 15 ",
    "is predicted to get ", formatFollowupPredictionNumber(fitted), " in the exam."
  )
  explanation = paste0(
    estimateOnly, " The 95% prediction interval for an individual student is ",
    formatFollowupPredictionNumber(prediction$predictionInterval$lwr), " to ",
    formatFollowupPredictionNumber(prediction$predictionInterval$upr), "."
  )

  testthat::expect_identical(addDeterministicResearchQuestionAnswer(explanation, model), explanation)

  # The estimate alone is not the whole answer.
  testthat::expect_match(
    addDeterministicResearchQuestionAnswer(estimateOnly, model),
    "For the research question",
    fixed = TRUE
  )
})

testthat::test_that("does not turn incomplete profiles into average students", {
  data = data.frame(
    Exam = c(42, 58, 81, 86, 35, 72),
    Test = c(9, 13, 15, 19, 8, 13),
    Attend = factor(c("No", "Yes", "Yes", "Yes", "No", "Yes"))
  )
  model = stats::lm(Exam ~ Attend + Test, data = data)
  question = "What exam mark would I get for Test = 15?"
  attr(model, "wmfm_research_question_objective") = buildResearchQuestionObjective(model, question)

  block = buildQuestionAwareExplanationPromptBlock(model)
  out = addDeterministicResearchQuestionAnswer("General explanation.", model)

  testthat::expect_match(block, "Write the full explanation of the model first", fixed = TRUE)
  testthat::expect_match(block, "Do not invent predictor values", fixed = TRUE)
  testthat::expect_match(out, "^General explanation[.]")
  testthat::expect_match(out, "Add Attend (No or Yes) in your own words", fixed = TRUE)
  testthat::expect_false(grepl("Attend =", out, fixed = TRUE))
})

testthat::test_that("developer Course example is hidden and prediction-first", {
  visibleExamples = listWMFMExamples(includeTestExamples = FALSE)
  developerExamples = listWMFMExamples(includeTestExamples = TRUE)

  testthat::expect_false("test-Course Question-Aware Prediction" %in% visibleExamples)
  testthat::expect_true("test-Course Question-Aware Prediction" %in% developerExamples)

  info = loadExampleSpec("test-Course Question-Aware Prediction")
  testthat::expect_match(info$researchQuestion, "Attend = Yes", fixed = TRUE)
  testthat::expect_match(info$researchQuestion, "Test = 15", fixed = TRUE)
})
