clearWmfmLlmCache = function(env = parent.frame()) {
  rm(list = ls(envir = .env_cache, all.names = TRUE), envir = .env_cache)
  withr::defer(
    rm(list = ls(envir = .env_cache, all.names = TRUE), envir = .env_cache),
    envir = env
  )
}

makeCountingChat = function(label = "explanation", className = "fakeChat") {
  state = new.env(parent = emptyenv())
  state$count = 0L
  chat = structure(
    list(
      chat = function(prompt) {
        state$count = state$count + 1L
        paste(label, state$count)
      }
    ),
    class = className
  )
  list(chat = chat, state = state)
}

makeAnchorMock = function(anchor) {
  function(...) {
    list(
      numericReference = anchor,
      promptText = paste("anchor prompt", anchor),
      cacheKey = anchor
    )
  }
}

cacheTestModel = function() {
  dat = data.frame(
    y = c(1.0, 2.1, 2.9, 4.2, 5.1),
    x = c(5, 6, 7, 8, 9)
  )
  stats::lm(y ~ x, data = dat)
}

test_that("lmExplanation reuses a response only while the prompt is unchanged", {
  clearWmfmLlmCache()
  local_mocked_bindings(buildModelNumericAnchorInfo = makeAnchorMock("mean"), .package = "WMFM")

  fit = cacheTestModel()
  counting = makeCountingChat()

  first = suppressWarnings(lmExplanation(fit, chat = counting$chat, useCache = TRUE))
  second = suppressWarnings(lmExplanation(fit, chat = counting$chat, useCache = TRUE))

  expect_identical(first, second)
  expect_identical(counting$state$count, 1L)

  local_mocked_bindings(buildModelNumericAnchorInfo = makeAnchorMock("zero"), .package = "WMFM")
  third = suppressWarnings(lmExplanation(fit, chat = counting$chat, useCache = TRUE))

  expect_identical(counting$state$count, 2L)
  expect_false(identical(third, first))
})

test_that("editing the data context gives a fresh explanation", {
  clearWmfmLlmCache()

  fit = cacheTestModel()
  counting = makeCountingChat()

  attr(fit, "wmfm_dataset_name") = "Uploaded data"
  attr(fit, "wmfm_dataset_doc") = "Scores from a first-year statistics course."
  first = suppressWarnings(lmExplanation(fit, chat = counting$chat, useCache = TRUE))

  attr(fit, "wmfm_dataset_doc") = "Yields from a fertiliser trial."
  second = suppressWarnings(lmExplanation(fit, chat = counting$chat, useCache = TRUE))

  expect_identical(counting$state$count, 2L)
  expect_false(identical(first, second))
})

test_that("switching provider or model gives a fresh explanation", {
  clearWmfmLlmCache()

  fit = cacheTestModel()
  ollama = makeCountingChat("ollama text", className = "fakeOllamaChat")
  claude = makeCountingChat("claude text", className = "fakeClaudeChat")

  fromOllama = suppressWarnings(lmExplanation(fit, chat = ollama$chat, useCache = TRUE))
  fromClaude = suppressWarnings(lmExplanation(fit, chat = claude$chat, useCache = TRUE))

  expect_match(fromOllama, "ollama text", fixed = TRUE)
  expect_match(fromClaude, "claude text", fixed = TRUE)
  expect_identical(claude$state$count, 1L)
})

test_that("useCache = FALSE always calls the model", {
  clearWmfmLlmCache()

  fit = cacheTestModel()
  counting = makeCountingChat()

  suppressWarnings(lmExplanation(fit, chat = counting$chat, useCache = FALSE))
  suppressWarnings(lmExplanation(fit, chat = counting$chat, useCache = FALSE))

  expect_identical(counting$state$count, 2L)
})

test_that("lmEquations reuses a response only while the prompt is unchanged", {
  clearWmfmLlmCache()
  local_mocked_bindings(buildModelNumericAnchorInfo = makeAnchorMock("mean"), .package = "WMFM")

  fit = cacheTestModel()
  counting = makeCountingChat("equation")

  first = suppressWarnings(lmEquations(fit, chat = counting$chat))
  second = suppressWarnings(lmEquations(fit, chat = counting$chat))

  expect_identical(first, second)
  expect_identical(counting$state$count, 1L)

  local_mocked_bindings(buildModelNumericAnchorInfo = makeAnchorMock("zero"), .package = "WMFM")
  third = suppressWarnings(lmEquations(fit, chat = counting$chat))

  expect_identical(counting$state$count, 2L)
  expect_false(identical(third, first))
})

test_that("cache keys depend on the prompt, the provider and the use", {
  chatA = structure(list(), class = "fakeChatA")
  chatB = structure(list(), class = "fakeChatB")

  key = buildWmfmLlmCacheKey("explanation", "prompt one", chatA)

  expect_identical(key, buildWmfmLlmCacheKey("explanation", "prompt one", chatA))
  expect_false(identical(key, buildWmfmLlmCacheKey("explanation", "prompt two", chatA)))
  expect_false(identical(key, buildWmfmLlmCacheKey("explanation", "prompt one", chatB)))
  expect_false(identical(key, buildWmfmLlmCacheKey("score", "prompt one", chatA)))
})

test_that("an ellmer chat is identified by provider and model", {
  withr::local_envvar(ANTHROPIC_API_KEY = "test-key-not-real")
  chat = ellmer::chat_anthropic(model = "claude-haiku-4-5")

  expect_identical(getWmfmChatIdentity(chat), "Anthropic/claude-haiku-4-5")
})

test_that("the cache keeps at most the configured number of entries, oldest out first", {
  clearWmfmLlmCache()
  withr::local_options(list(wmfm.llm_cache_max_entries = 3L))

  for (i in 1:5) {
    setWmfmLlmCacheValue(paste0("key", i), i)
  }

  expect_null(getWmfmLlmCacheValue("key1"))
  expect_null(getWmfmLlmCacheValue("key2"))
  expect_identical(getWmfmLlmCacheValue("key5"), 5L)
  expect_identical(sort(ls(.env_cache)), c("key3", "key4", "key5"))

  setWmfmLlmCacheValue("key3", 33L)
  setWmfmLlmCacheValue("key6", 6L)
  expect_identical(getWmfmLlmCacheValue("key3"), 33L)
  expect_null(getWmfmLlmCacheValue("key4"))
})

test_that("the model summary stays in the prompt even when the dataset name is missing", {
  fit = cacheTestModel()
  attr(fit, "wmfm_dataset_doc") = "Yields from a fertiliser trial."

  prompt = lmToExplanationPrompt(fit)

  expect_match(prompt, "Number of observations", fixed = TRUE)
  expect_match(prompt, "Yields from a fertiliser trial.", fixed = TRUE)
})
