test_that("settings page includes an Ollama low-thinking switch", {
  uiText = renderedAppUi()

  expect_match(uiText, "id=\"providerConfig_ollamaThinkLow\" type=\"checkbox\"", fixed = TRUE)
  expect_match(uiText, "Default to low thinking for Ollama", fixed = TRUE)
  expect_match(uiText, "margin-bottom: 6px;", fixed = TRUE)
})

test_that("the low-thinking switch is kept for the Ollama provider", {
  localWmfmAppTestEnv()

  withAppTestServer({
    expect_false(isTRUE(rv$activeOllamaThinkLow))
    session$setInputs(providerConfig_backend = "ollama")
    session$setInputs(providerConfig_ollamaThinkLow = TRUE)
    expect_true(isTRUE(rv$activeOllamaThinkLow))
  })

  expect_true(isTRUE(readWmfmConfig()$ollamaThinkLow))
})

test_that("getChatProvider sends think low through ellmer params", {
  withr::local_options(list(
    wmfm.chat_backend = "ollama",
    wmfm.ollama_base_url = "http://mock-ollama",
    wmfm.ollama_model = "mock-model"
  ))
  testthat::local_mocked_bindings(
    chat_ollama = function(base_url, model, params = NULL, ...) {
      list(base_url = base_url, model = model, params = params)
    },
    .package = "WMFM"
  )

  expect_null(getChatProvider(ollamaThinkLow = FALSE)$params)
  expect_identical(getChatProvider(ollamaThinkLow = TRUE)$params$extra_args$think, "low")
})

test_that("the app starts with a saved non-Ollama provider", {
  localWmfmAppTestEnv()
  writeWmfmConfig(list(backend = "claude"))

  withAppTestServer({
    expect_identical(rv$activeChatBackend, "claude")
  })
})
