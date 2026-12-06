testthat::test_that("runModel() restores wmfm.ollama_base_url after the call", {
  withr::local_options(wmfm.ollama_base_url = "http://caller")

  seenUrl = NULL
  testthat::local_mocked_bindings(
    getModelEquations = function(...) {
      seenUrl <<- getOption("wmfm.ollama_base_url")
      NULL
    },
    .package = "WMFM"
  )

  suppressWarnings(suppressMessages(utils::capture.output(
    runModel(
      data = mtcars,
      formula = mpg ~ wt,
      generateExplanation = FALSE,
      ollamaBaseUrl = "http://temporary"
    )
  )))

  testthat::expect_identical(seenUrl, "http://temporary")
  testthat::expect_identical(getOption("wmfm.ollama_base_url"), "http://caller")
})

testthat::test_that("runWMFMApp() leaves options alone until the app starts", {
  withr::local_options(wmfm.ollama_base_url = NULL)

  app = suppressMessages(runWMFMApp(ollamaBaseUrl = "http://temporary"))

  testthat::expect_null(getOption("wmfm.ollama_base_url"))
  testthat::expect_s3_class(app, "shiny.appobj")
})

testthat::test_that("the app start hook sets the option and restores it on stop", {
  withr::local_options(wmfm.ollama_base_url = "http://caller")

  testthat::expect_null(makeAppOllamaOptionOnStart(NULL))

  stopCallbacks = list()
  testthat::local_mocked_bindings(
    onStop = function(fun, session = NULL) {
      stopCallbacks[[length(stopCallbacks) + 1]] <<- fun
      invisible(NULL)
    },
    .package = "shiny"
  )

  onStart = makeAppOllamaOptionOnStart("http://temporary")
  onStart()
  testthat::expect_identical(getOption("wmfm.ollama_base_url"), "http://temporary")

  testthat::expect_length(stopCallbacks, 1)
  stopCallbacks[[1]]()
  testthat::expect_identical(getOption("wmfm.ollama_base_url"), "http://caller")
})
