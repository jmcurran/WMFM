# End-to-end tests for the provider settings and for example set-up details.
# Helpers are in helper-app-server.R.

test_that("the save button refuses a provider whose credentials are missing", {
  state = localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(providerConfig_backend = "claude")
    session$setInputs(saveProviderConfigBtn = 1L)
    expect_match(rv$providerConfigSaveStatus, "not saved because required credentials are missing", fixed = TRUE)

    withr::local_envvar(ANTHROPIC_API_KEY = "sk-test-not-a-real-key")
    session$setInputs(saveProviderConfigBtn = 2L)
    expect_match(rv$providerConfigSaveStatus, "Provider config saved", fixed = TRUE)
    expect_identical(rv$activeChatBackend, "claude")
  })

  expect_identical(readWmfmConfig()$backend, "claude")
  raw = paste(readLines(wmfmConfigPath(), warn = FALSE), collapse = "\n")
  expect_false(grepl("sk-test-not-a-real-key", raw, fixed = TRUE))
  expect_false(grepl("sk-test-not-a-real-key", paste(appTestNotifications(state), collapse = " "), fixed = TRUE))
})

test_that("a deployed app does not let browser users change the provider", {
  localWmfmAppTestEnv()
  withr::local_envvar(WMFM_DEPLOYED_APP = "1", ANTHROPIC_API_KEY = "sk-test-not-a-real-key")

  withAppTestServer({
    session$setInputs(providerConfig_backend = "claude")
    session$setInputs(saveProviderConfigBtn = 1L)
    expect_false(identical(rv$activeChatBackend, "claude"))
  })

  expect_false(file.exists(wmfmConfigPath()))
})

test_that("model discovery is offered only for Ollama", {
  state = localWmfmAppTestEnv()
  withr::local_envvar(ANTHROPIC_API_KEY = "sk-test-not-a-real-key")

  withAppTestServer({
    session$setInputs(providerConfig_backend = "claude")
    session$setInputs(refreshOllamaModelsBtn = 1L)
  })

  expect_match(appTestNotifications(state, "warning"), "only available for Ollama", fixed = TRUE, all = FALSE)
})

test_that("loading an example applies its adjustment variables", {
  localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(exampleName = "DiamondsIV")
    session$setInputs(loadExampleBtn = 1L)
    expect_identical(rv$loadedExample$name, "DiamondsIV")
    expect_setequal(rv$adjustmentVariables, c("cut", "color", "clarity"))
  })
})
