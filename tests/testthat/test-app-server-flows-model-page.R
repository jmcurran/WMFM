# End-to-end tests for the model page after fitting (summary, equations,
# plots, contrasts), model set-up (response choice, derived variables, data
# context, follow-up questions), startup and developer mode. Helpers are in
# helper-app-server.R.

appTestFittedSession = function(session, formula = "Exam ~ Test + Attend", data = appTestExamData()) {
  session$setInputs(data_source = "upload")
  session$setInputs(file = appTestUpload(data))
  appTestFit(session, formula)
}

renderedText = function(x) {
  paste(unlist(x), collapse = " ")
}

test_that("the model summary says no model is fitted, then shows the fit", {
  localWmfmAppTestEnv()

  withAppTestServer({
    expect_match(output$model_output, "No model fitted yet.", fixed = TRUE)

    appTestFittedSession(session)

    expect_match(output$model_output, "Coefficients", fixed = TRUE)
    expect_match(output$model_output, "AttendYes", fixed = TRUE)
  })
})

test_that("fitted equations and fitted means are shown after fitting", {
  localWmfmAppTestEnv()

  withAppTestServer({
    appTestFittedSession(session)

    expect_match(renderedText(output$model_equations), "Exam", fixed = TRUE)
    expect_true(nzchar(renderedText(output$model_equations_header)))
    expect_true(nzchar(renderedText(output$fitted_means)))
  })
})

test_that("plots are drawn for the fitted model", {
  localWmfmAppTestEnv()

  withAppTestServer({
    appTestFittedSession(session, formula = "Exam ~ Test")

    expect_true(nzchar(renderedText(output$modelPlotTypeUi)))
    plot = suppressWarnings(output$model_plot)
    expect_true(is.list(plot) && nzchar(plot$src %||% ""))
  })
})

test_that("a student can add a pairwise contrast and compute it", {
  state = localWmfmAppTestEnv()

  withAppTestServer({
    suppressWarnings(appTestFittedSession(session, formula = "Exam ~ Attend"))

    session$setInputs(
      contrastType = "pairwise",
      contrastFactor = "Attend",
      contrastCiType = "standard",
      contrastLevel1 = "Yes",
      contrastLevel2 = "No"
    )
    session$setInputs(addContrastBtn = 1L)
    expect_identical(contrastPairs(), "No - Yes")

    session$setInputs(addContrastBtn = 2L)
    expect_identical(contrastPairs(), "No - Yes")

    session$setInputs(computeContrastsBtn = 1L)
    result = renderedText(output$contrastResult)
    expect_match(result, "Attend: No - Yes", fixed = TRUE)
    expect_match(result, "95%", fixed = TRUE)
  })

  expect_match(appTestNotifications(state), "already", fixed = TRUE, all = FALSE)
})

test_that("choosing a response builds the formula, and a derived variable can be added", {
  state = localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))

    session$setInputs(response_var = "Exam")
    expect_match(rv$autoFormula %||% "", "^Exam ~")

    session$setInputs(derivedVarTextModal = "logTest = log(Test)")
    session$setInputs(confirmAddDerivedVarBtn = 1L)
    expect_true("logTest" %in% names(rv$data))
    expect_equal(rv$data$logTest, log(rv$data$Test))
    expect_false(is.null(rv$variableTransformations$logTest))

    # Choosing a derived variable as the response rewrites a formula that
    # still uses the original expression.
    session$setInputs(derivedVarTextModal = "logExam = log(Exam)")
    session$setInputs(confirmAddDerivedVarBtn = 2L)
    session$setInputs(formula_text = "log(Exam) ~ Test")
    session$setInputs(response_var = "logExam")
    expect_identical(rv$autoFormula, "logExam ~ Test")

    session$setInputs(derivedVarTextModal = "bad = system('echo injected')")
    session$setInputs(confirmAddDerivedVarBtn = 3L)
    expect_false("bad" %in% names(rv$data))
  })

  expect_match(appTestNotifications(state, "error"), "can't use the function 'system()'", fixed = TRUE, all = FALSE)
})

test_that("the data-context dialog saves the student's description", {
  localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))

    expect_match(renderedText(output$modelHelpBtnUi), "Not provided", fixed = TRUE)

    session$setInputs(userDatasetContextModal = "  Marks from a first-year course.  ")
    session$setInputs(saveUserDatasetContextBtn = 1L)

    expect_identical(rv$userDatasetContext, "Marks from a first-year course.")
    button = renderedText(output$modelHelpBtnUi)
    expect_match(button, "Edit data context", fixed = TRUE)
    expect_no_match(button, "Not provided", fixed = TRUE)
  })
})

test_that("a follow-up question is attached to the fitted model", {
  localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    session$setInputs(modelFollowupQuestion = "  What exam mark is predicted for a test mark of 12?  ")
    expect_identical(rv$modelFollowupQuestion, "What exam mark is predicted for a test mark of 12?")

    appTestFit(session, "Exam ~ Test")

    expect_identical(
      attr(modelFit(), "wmfm_model_followup_question"),
      "What exam mark is predicted for a test mark of 12?"
    )
    expect_false(is.null(attr(modelFit(), "wmfm_model_followup_payload")))
  })
})

test_that("startup offers the bundled examples", {
  localWmfmAppTestEnv()

  withAppTestServer({
    expect_false(is.null(exampleLoadStatus()))
    expect_true(nzchar(output$exampleLoadStatus))
    expect_true(nzchar(output$packageScanStatus))
    expect_false(isTRUE(developerModeUnlocked()))
  })
})

test_that("developer mode needs the password in every new session", {
  state = localWmfmAppTestEnv()
  withr::local_envvar(
    WMFM_SHOW_DEVELOPER_MODE = "1",
    WMFM_DEVELOPER_MODE_PASSWORD_HASH = makeDeveloperModePasswordHash("correct horse")
  )

  withAppTestServer({
    expect_false(isTRUE(developerModeUnlocked()))

    session$setInputs(developerModeToggle = TRUE)
    session$setInputs(developerModePassword = "wrong")
    session$setInputs(confirmDeveloperModeUnlockBtn = 1L)
    expect_false(isTRUE(developerModeUnlocked()))

    session$setInputs(developerModePassword = "correct horse")
    session$setInputs(confirmDeveloperModeUnlockBtn = 2L)
    expect_true(isTRUE(developerModeUnlocked()))
  })

  # A later session (another student on a deployed server, or the same user
  # after a restart) must start locked.
  withAppTestServer({
    expect_false(isTRUE(developerModeUnlocked()))
  })
})
