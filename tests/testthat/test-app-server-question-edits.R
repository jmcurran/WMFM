# Editing the research or follow-up question after a fit re-routes the
# questions without refitting, clears the explanation that answered the old
# questions, and keeps work tied to the fit (contrasts, the student's own
# explanation).

questionEditModel = function() {
  data(course.df, package = "s20x")
  stats::lm(Exam ~ Attend + Test, data = course.df)
}

test_that("applyModelQuestions routes both questions and builds prompt diagnostics", {
  model = questionEditModel()
  result = applyModelQuestions(
    model,
    researchQuestion = "Will I do well if I attend and got 15/20 in the test?",
    followupQuestion = "What is the predicted exam mark when Attend = No and Test = 10?"
  )

  routed = result$model
  expect_identical(attr(routed, "wmfm_research_question_raw"), "Will I do well if I attend and got 15/20 in the test?")
  expect_identical(attr(routed, "wmfm_research_question_objective")$archetype, "individual_prediction")
  expect_identical(attr(routed, "wmfm_model_followup_payload")$predictionResult$status, "ok")
  expect_true(nzchar(result$promptDiagnostics$assembledPrompt))
  expect_identical(coef(routed), coef(model))
})

test_that("an empty research question removes the research-question attributes", {
  model = attachResearchQuestionToModel(questionEditModel(), "How is the exam related to the test?")
  model = attachResearchQuestionToModel(model, "  ")

  expect_null(attr(model, "wmfm_research_question"))
  expect_null(attr(model, "wmfm_research_question_route"))
  expect_null(attr(model, "wmfm_research_question_objective"))
})

test_that("modelQuestionsChanged compares the questions on screen with the model's", {
  model = applyModelQuestions(questionEditModel(), "How is the exam related to the test?", "")$model

  expect_false(modelQuestionsChanged(model, "How is the exam related to the test?", ""))
  expect_false(modelQuestionsChanged(model, "  How is the exam related to the test?  ", ""))
  expect_true(modelQuestionsChanged(model, "Will I pass?", ""))
  expect_true(modelQuestionsChanged(model, "How is the exam related to the test?", "What about Attend?"))
  expect_false(modelQuestionsChanged(NULL, "anything", ""))
})

test_that("editing the research question after a fit re-routes it and clears the explanation", {
  localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    suppressWarnings(appTestFit(session, "Exam ~ Attend + Test"))
    fitted = modelFit()
    fitToken = attr(fitted, "wmfm_fit_token")
    expect_length(rv$analysisRecipe$sections$predictions, 0)

    session$setInputs(
      contrastType = "pairwise",
      contrastFactor = "Attend",
      contrastLevel1 = "Yes",
      contrastLevel2 = "No"
    )
    session$setInputs(addContrastBtn = 1L)
    session$setInputs(studentExplanationText = "My own explanation.")
    rv$modelExplanation = "An explanation of the old question."

    newQuestion = "Will I do well if I attend and got 15/20 in the test?"
    session$setInputs(researchQuestion = newQuestion)
    session$elapse(1000)

    edited = modelFit()
    expect_identical(attr(edited, "wmfm_research_question_raw"), newQuestion)
    expect_identical(attr(edited, "wmfm_research_question_objective")$archetype, "individual_prediction")
    expect_identical(attr(edited, "wmfm_fit_token"), fitToken)
    expect_identical(coef(edited), coef(fitted))
    expect_null(rv$modelExplanation)
    expect_match(rv$explanationPromptDiagnostics$assembledPrompt, newQuestion, fixed = TRUE)

    # The script's predictions follow the new question; the fit's contrasts stay.
    predictions = rv$analysisRecipe$sections$predictions
    expect_length(predictions, 1)
    expect_identical(predictions[[1]]$question, newQuestion)
    expect_identical(contrastPairs(), "No - Yes")
  })
})

test_that("editing the follow-up question after a fit re-routes it", {
  localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    suppressWarnings(appTestFit(session, "Exam ~ Attend + Test"))
    rv$modelExplanation = "An explanation without a follow-up."

    session$setInputs(modelFollowupQuestion = "What is the predicted Exam when Attend = Yes and Test = 12?")
    session$elapse(1000)

    payload = attr(modelFit(), "wmfm_model_followup_payload")
    expect_identical(payload$predictionResult$status, "ok")
    expect_null(rv$modelExplanation)
  })
})

test_that("an unchanged question does not clear the explanation", {
  localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    suppressWarnings(appTestFit(session, "Exam ~ Attend + Test"))
    rv$modelExplanation = "The current explanation."

    session$setInputs(researchQuestion = "  How is the exam mark related to the test mark?  ")
    session$elapse(1000)

    expect_identical(rv$modelExplanation, "The current explanation.")
  })
})

test_that("refitting still resets contrasts and the student's explanation", {
  localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    suppressWarnings(appTestFit(session, "Exam ~ Attend + Test"))
    session$setInputs(
      contrastType = "pairwise",
      contrastFactor = "Attend",
      contrastLevel1 = "Yes",
      contrastLevel2 = "No"
    )
    session$setInputs(addContrastBtn = 1L)
    expect_identical(contrastPairs(), "No - Yes")

    suppressWarnings(appTestFit(session, "Exam ~ Attend + Test", clicks = 2L))

    expect_length(contrastPairs(), 0)
  })
})
