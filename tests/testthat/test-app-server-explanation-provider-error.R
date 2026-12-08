# When the language model call fails (for example, an Ollama server that is
# not running), the app must say why there is no explanation. No real
# language model is called: the provider is a stand-in that fails.

test_that("a failed provider call is reported in the explanation panel and a notification", {
  state = localWmfmAppTestEnv()
  failingChat = structure(
    list(chat = function(prompt, ...) {
      stop("Cannot connect to http://localhost:11434: connection refused")
    }),
    class = "wmfmFakeTestChat"
  )
  testthat::local_mocked_bindings(
    getChatProvider = function(...) failingChat,
    .package = "WMFM"
  )

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    appTestFit(session, "Exam ~ Test", clicks = 1L)
    session$setInputs(generateModelExplanationBtn = 1L)

    expect_null(rv$modelExplanation)
    expect_match(rv$modelExplanationMessage, "could not be generated", fixed = TRUE)
    expect_match(rv$modelExplanationMessage, "connection refused", fixed = TRUE)

    panel = paste(unlist(output$model_explanation), collapse = " ")
    expect_match(panel, "connection refused", fixed = TRUE)
    expect_match(panel, "Explain this model", fixed = TRUE)
  })

  expect_true(any(grepl("connection refused", appTestNotifications(state, "error"), fixed = TRUE)))
})

test_that("buildAppExplanation passes provider errors to the caller", {
  failingChat = list(chat = function(prompt, ...) stop("provider unavailable"))
  model = stats::lm(mpg ~ wt, data = mtcars)

  expect_error(
    buildAppExplanation(model, chatProvider = failingChat, useExplanationCache = FALSE),
    "provider unavailable",
    fixed = TRUE
  )
})

test_that("the failure message masks anything that looks like an API key", {
  message = buildExplanationGenerationFailedMessage(
    "HTTP 401: invalid x-api-key sk-ant-abc123DEF456ghi789"
  )

  expect_match(message, "HTTP 401", fixed = TRUE)
  expect_match(message, "[hidden]", fixed = TRUE)
  expect_false(grepl("abc123DEF456", message, fixed = TRUE))
})

test_that("the request panel shows a failure reason only when there is one", {
  plain = paste(as.character(buildModelExplanationRequestUi(modelAvailable = TRUE)), collapse = " ")
  failed = paste(
    as.character(buildModelExplanationRequestUi(modelAvailable = TRUE, message = "Server unreachable.")),
    collapse = " "
  )

  expect_false(grepl("wmfm-explanation-error", plain, fixed = TRUE))
  expect_match(failed, "Server unreachable.", fixed = TRUE)
  expect_match(failed, "Explain this model", fixed = TRUE)
})
