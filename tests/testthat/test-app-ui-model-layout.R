testthat::test_that("model tab contains response transformation and interaction controls", {
  appUiText = renderedAppUi()

  testthat::expect_true(grepl("id=\"responseTransformationMode\"", appUiText, fixed = TRUE))
  testthat::expect_true(grepl("Response transformation", appUiText, fixed = TRUE))
  testthat::expect_true(grepl("wmfm-optional-controls-row", appUiText, fixed = TRUE))
  testthat::expect_true(grepl("wmfm-optional-controls-label", appUiText, fixed = TRUE))
  testthat::expect_true(grepl("wmfm-optional-info-icon", appUiText, fixed = TRUE))
  testthat::expect_true(grepl("Both", appUiText, fixed = TRUE))
  testthat::expect_true(grepl("Model scale", appUiText, fixed = TRUE))
  testthat::expect_true(grepl("Original response scale", appUiText, fixed = TRUE))
  testthat::expect_true(grepl("Choose how explanations should use an invertible transformation", appUiText, fixed = TRUE))

  testthat::expect_true(grepl("id=\"interaction_label_ui\"", appUiText, fixed = TRUE))
  testthat::expect_true(grepl("id=\"interaction_ui\"", appUiText, fixed = TRUE))
})

testthat::test_that("variable bucket headers use a shared aligned structure", {
  localWmfmAppTestEnv()
  testthat::expect_true(grepl("align-items: center", renderedAppUi(), fixed = TRUE))

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    session$setInputs(response_var = "Exam")

    buckets = paste(unlist(output$var_buckets), collapse = " ")
    testthat::expect_true(grepl("wmfm-variable-bucket-header", buckets, fixed = TRUE))
    testthat::expect_true(grepl("wmfm-variable-bucket-title", buckets, fixed = TRUE))
    testthat::expect_true(grepl("addDerivedVarBtn", buckets, fixed = TRUE))
    testthat::expect_true(grepl("Add variable", buckets, fixed = TRUE))
    testthat::expect_true(grepl("Factors</span>", buckets, fixed = TRUE))
    testthat::expect_true(grepl("Numeric</span>", buckets, fixed = TRUE))
  })
})

testthat::test_that("data context status is rendered beside the data context button", {
  localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))

    control = paste(unlist(output$modelHelpBtnUi), collapse = " ")
    inlineControlPosition = regexpr("wmfm-data-context-inline-control", control, fixed = TRUE)[[1]]
    buttonPosition = regexpr("id=\"modelHelpBtn\"", control, fixed = TRUE)[[1]]
    statusPosition = regexpr("Not provided", control, fixed = TRUE)[[1]]

    testthat::expect_true(inlineControlPosition > 0)
    testthat::expect_true(buttonPosition > inlineControlPosition)
    testthat::expect_true(statusPosition > buttonPosition)
  })
})
