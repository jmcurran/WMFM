# End-to-end tests that drive the real app server (appServer) the way a
# student does: set inputs, press buttons, and check what the app shows.
# Helpers are in helper-app-server.R.

test_that("a student can upload a CSV file, fit a model and see equations", {
  state = localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    expect_identical(names(rv$data), c("Exam", "Test", "Attend"))

    appTestFit(session, "Exam ~ Test + Attend")

    model = modelFit()
    expect_s3_class(model, "lm")
    expect_identical(names(stats::coef(model)), c("(Intercept)", "Test", "AttendYes"))
    expect_false(is.null(rv$modelEquations))
    expect_false(is.null(rv$analysisRecipe))

    formulaDisplay = paste(unlist(output$model_formula), collapse = " ")
    expect_match(formulaDisplay, "Exam", fixed = TRUE)

    # Fitting is deterministic: no explanation is requested until the
    # student asks for one.
    expect_null(rv$modelExplanation)
  })

  expect_length(state$prompts, 0)
  expect_length(appTestNotifications(state, "error"), 0)
})

test_that("code typed in the formula box is rejected and never run", {
  state = localWmfmAppTestEnv()
  withr::local_envvar(WMFM_APP_FLOW_INJECTION = "")

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))

    appTestFit(session, "Exam ~ Test + I(Sys.setenv(WMFM_APP_FLOW_INJECTION = 'ran'))")
    expect_null(modelFit())

    session$setInputs(formula_text = "{Sys.setenv(WMFM_APP_FLOW_INJECTION = 'ran'); Exam ~ Test}")
    output$formula_status
  })

  expect_identical(Sys.getenv("WMFM_APP_FLOW_INJECTION"), "")
  expect_match(appTestNotifications(state, "error"), "can't use the function 'Sys.setenv()'", fixed = TRUE, all = FALSE)
})

test_that("a model that can't be fitted is explained and the session carries on", {
  state = localWmfmAppTestEnv()
  data = appTestExamData()
  data$Room = "A"

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(data))
    session$setInputs(factors = "Room")

    appTestFit(session, "Exam ~ Room", clicks = 1L)
    expect_null(modelFit())

    appTestFit(session, "Exam ~ Test", clicks = 2L)
    expect_s3_class(modelFit(), "lm")
  })

  expect_match(appTestNotifications(state, "error"), "only one level", fixed = TRUE, all = FALSE)
})

test_that("aliased terms are named instead of breaking later steps", {
  state = localWmfmAppTestEnv()
  data = appTestExamData()
  data$TestCopy = data$Test * 2

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(data))

    appTestFit(session, "Exam ~ Test + TestCopy")
    expect_null(modelFit())
  })

  expect_match(appTestNotifications(state, "error"), "can't be estimated: TestCopy", fixed = TRUE, all = FALSE)
})

test_that("fit warnings such as perfect separation reach the student", {
  state = localWmfmAppTestEnv()
  data = data.frame(Pass = c(0, 0, 0, 0, 1, 1, 1, 1), Test = c(3, 4, 5, 6, 11, 12, 13, 14))

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(data))

    appTestFit(session, "Pass ~ Test", modelType = "logistic",
               researchQuestion = "Does the test mark predict passing?")
    expect_s3_class(modelFit(), "glm")
  })

  expect_match(appTestNotifications(state, "warning"), "separates the two outcomes", fixed = TRUE, all = FALSE)
})

test_that("an ordered factor keeps its first level as the baseline", {
  localWmfmAppTestEnv()
  data = appTestExamData()
  data$Effort = factor(rep(c("low", "medium", "high"), 4), levels = c("low", "medium", "high"), ordered = TRUE)

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(data, extension = "rda"))
    session$setInputs(factors = "Effort")

    # A factor-only model has three distinct fitted values, so the residual
    # plot's loess smoother warns; that is unrelated to this test.
    suppressWarnings(appTestFit(session, "Exam ~ Effort"))

    expect_identical(names(stats::coef(modelFit())), c("(Intercept)", "Effortmedium", "Efforthigh"))
  })
})

test_that("a requested explanation uses the student's data context, and editing it gives a fresh one", {
  state = localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    rv$userDatasetContext = "Marks from a first-year statistics course."

    appTestFit(session, "Exam ~ Test", clicks = 1L)
    session$setInputs(generateModelExplanationBtn = 1L)

    expect_match(rv$modelExplanation, "FAKE-LLM-REPLY about exam marks.", fixed = TRUE)
    expect_length(state$prompts, 1)
    expect_match(state$prompts[[1]], "Marks from a first-year statistics course.", fixed = TRUE)
    expect_match(state$prompts[[1]], "Number of observations", fixed = TRUE)
    expect_match(paste(unlist(output$model_explanation), collapse = " "), "FAKE-LLM-REPLY", fixed = TRUE)

    rv$userDatasetContext = "Marks from a second-year course."
    appTestFit(session, "Exam ~ Test", clicks = 2L)
    session$setInputs(generateModelExplanationBtn = 2L)

    expect_length(state$prompts, 2)
    expect_match(state$prompts[[2]], "second-year course", fixed = TRUE)
  })
})

test_that("asking for an explanation before fitting gives a prompt to fit first", {
  state = localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(generateModelExplanationBtn = 1L)
    expect_null(rv$modelExplanation)
  })

  expect_match(appTestNotifications(state, "warning"), "Fit a model before requesting an explanation", fixed = TRUE)
  expect_length(state$prompts, 0)
})

test_that("a bundled example loads and fits", {
  state = localWmfmAppTestEnv()
  exampleName = listWMFMExamples()
  exampleName = if (is.data.frame(exampleName)) exampleName$name[[1]] else exampleName[[1]]
  spec = loadExampleSpec(exampleName)$spec

  withAppTestServer({
    session$setInputs(exampleName = exampleName)
    session$setInputs(loadExampleBtn = 1L)
    expect_identical(rv$loadedExample$name, exampleName)

    appTestFit(session, spec$formula, modelType = spec$modelType,
               researchQuestion = rv$researchQuestion %||% "What does the model show?")
    expect_false(is.null(modelFit()))
    expect_identical(attr(modelFit(), "wmfm_example_name"), exampleName)
  }, onCran = TRUE)

  expect_length(appTestNotifications(state, "error"), 0)
})

test_that("uploading data after loading an example drops the example's context", {
  localWmfmAppTestEnv()
  exampleName = listWMFMExamples()
  exampleName = if (is.data.frame(exampleName)) exampleName$name[[1]] else exampleName[[1]]

  for (extension in c("csv", "rda")) {
    withAppTestServer({
      session$setInputs(exampleName = exampleName)
      session$setInputs(loadExampleBtn = 1L)
      expect_false(is.null(rv$loadedExample))

      session$setInputs(data_source = "upload")
      session$setInputs(file = appTestUpload(appTestExamData(), extension = extension))

      expect_null(rv$loadedExample, info = extension)

      appTestFit(session, "Exam ~ Test")
      expect_null(attr(modelFit(), "wmfm_example_name"), info = extension)
    })
  }
})

test_that("the analysis download contains a script for the fitted model", {
  localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    appTestFit(session, "Exam ~ Test + Attend")

    downloadPath = output$analysisDownload
    expect_true(file.exists(downloadPath))

    listing = utils::unzip(downloadPath, list = TRUE)$Name
    expect_true(any(grepl("[.]qmd$", listing)))

    unzipDir = withr::local_tempdir()
    utils::unzip(downloadPath, exdir = unzipDir)
    script = paste(readLines(list.files(unzipDir, pattern = "[.]qmd$", recursive = TRUE, full.names = TRUE)[[1]], warn = FALSE), collapse = "\n")
    expect_match(script, "Exam ~ Test + Attend", fixed = TRUE)
  })
})
