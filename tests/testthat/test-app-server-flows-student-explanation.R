# End-to-end tests for the "write your own explanation" workflow: the
# student writes an explanation, inserts numbers from the model, and asks
# WMFM to check it. Checking is deterministic, so no LLM is called.
# Helpers are in helper-app-server.R.

localRecordStudentInserts = function(env = parent.frame()) {
  inserted = new.env(parent = emptyenv())
  inserted$text = character(0)
  testthat::local_mocked_bindings(
    studentExplanationInsert = function(session, text) {
      inserted$text = c(inserted$text, text)
      invisible(NULL)
    },
    .package = "WMFM",
    .env = env
  )
  inserted
}

test_that("a student explanation is checked against the fitted model", {
  state = localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(checkStudentExplanation = 1L)
    expect_match(output$studentExplanationFeedbackStatus, "Fit a model before checking", fixed = TRUE)

    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    appTestFit(session, "Exam ~ Test")

    session$setInputs(checkStudentExplanation = 2L)
    expect_match(output$studentExplanationFeedbackStatus, "Write an explanation before", fixed = TRUE)

    session$setInputs(studentExplanationText = paste(
      "Students with higher test marks tend to have higher exam marks.",
      "Each extra test mark is associated with an increase in the expected exam mark."
    ))
    session$setInputs(checkStudentExplanation = 3L)
    expect_match(output$studentExplanationFeedbackStatus, "Explanation checked.", fixed = TRUE)
    expect_true(nzchar(paste(unlist(output$studentExplanationFeedbackUi), collapse = " ")))

    session$setInputs(studentExplanationText = "Test marks predict exam marks.")
    expect_match(output$studentExplanationFeedbackStatus, "has changed", fixed = TRUE)
  })

  expect_length(state$prompts, 0)
})

test_that("a student can insert a coefficient sentence with its interval", {
  localWmfmAppTestEnv()
  inserted = localRecordStudentInserts()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    appTestFit(session, "Exam ~ Test")

    session$setInputs(openStudentCoefficientDialog = 1L)
    session$setInputs(
      studentCoefficientTerm = "Test",
      studentCoefficientScale = "coefficient",
      studentCoefficientInterval = TRUE
    )
    session$setInputs(insertStudentCoefficient = 1L)
  })

  expect_length(inserted$text, 1)
  expect_match(inserted$text, "the estimated coefficient for Test is", fixed = TRUE)
  expect_match(inserted$text, "95% confidence interval from", fixed = TRUE)
})
