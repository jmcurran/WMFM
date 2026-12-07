test_that("provider settings status lines use concise active-profile format and hide secrets", {
  tmpDir = tempfile("wmfm-provider-settings-")
  withr::local_options(list(wmfm.config_dir = tmpDir))
  withr::local_envvar(list(ANTHROPIC_API_KEY = "super-secret-value"), .local_envir = parent.frame())

  statusLines = buildProviderSettingsStatusLines(buildProviderSettingsState())
  statusText = paste(statusLines, collapse = "\n")

  expect_match(statusText, "Active provider:", fixed = TRUE)
  expect_match(statusText, "Model:", fixed = TRUE)
  expect_match(statusText, "Status:", fixed = TRUE)
  expect_match(statusText, "API key values are never stored or displayed by WMFM.", fixed = TRUE)
  expect_false(grepl("super-secret-value", statusText, fixed = TRUE))
})

test_that("non-secret provider config preparation and persistence exclude key-like fields", {
  tmpDir = tempfile("wmfm-provider-settings-write-")
  withr::local_options(list(wmfm.config_dir = tmpDir))

  prepared = prepareNonSecretProviderConfig(
    backend = " claude ",
    ollamaBaseUrl = " http://localhost:11434 ",
    ollamaModel = " llama3.2 ",
    ollamaThinkLow = TRUE
  )

  expect_identical(prepared$backend, "claude")
  expect_identical(prepared$ollamaBaseUrl, "http://localhost:11434")
  expect_identical(prepared$ollamaModel, "llama3.2")
  expect_true(prepared$ollamaThinkLow)

  saveNonSecretProviderConfig(c(
    prepared,
    list(
      anthropicApiKey = "never-save-me",
      ANTHROPIC_API_KEY = "never-save-me-either",
      apiKey = "still-never-save"
    )
  ))

  persisted = readWmfmConfig()
  expect_identical(persisted$backend, "claude")
  expect_identical(persisted$ollamaBaseUrl, "http://localhost:11434")
  expect_identical(persisted$ollamaModel, "llama3.2")
  expect_true(persisted$ollamaThinkLow)
  expect_false(any(grepl("key", names(persisted), ignore.case = TRUE)))
})

test_that("provider config persistence is independent of developer-mode state", {
  tmpDir = tempfile("wmfm-provider-settings-developer-mode-")
  withr::local_options(list(wmfm.config_dir = tmpDir))

  saveNonSecretProviderConfig(list(
    backend = "claude",
    ollamaBaseUrl = "http://custom",
    ollamaModel = "custom-model",
    ollamaThinkLow = FALSE
  ))

  persisted = readWmfmConfig()
  expect_identical(persisted$backend, "claude")
  expect_null(persisted$developerModeEnabled)
})

test_that("resetNonSecretProviderConfig restores defaults", {
  tmpDir = tempfile("wmfm-provider-settings-reset-")
  withr::local_options(list(wmfm.config_dir = tmpDir))

  saveNonSecretProviderConfig(list(
    backend = "claude",
    ollamaBaseUrl = "http://custom",
    ollamaModel = "custom-model",
    ollamaThinkLow = TRUE
  ))

  resetNonSecretProviderConfig()

  persisted = readWmfmConfig()
  expect_identical(persisted$backend, wmfmProviderDefaults()$backend)
  expect_identical(persisted$ollamaModel, wmfmProviderDefaults()$ollamaModel)
  expect_null(persisted$developerModeEnabled)
})

test_that("provider settings expose provider registry controls instead of old inline Ollama controls", {
  withr::local_envvar(WMFM_SHOW_DEVELOPER_MODE = "1")
  uiText = renderedAppUi()

  expect_match(uiText, "id=\"providerRegistryTable\"", fixed = TRUE)
  expect_match(uiText, "id=\"addProviderProfileBtn\"", fixed = TRUE)
  expect_match(uiText, "id=\"removeProviderProfileBtn\"", fixed = TRUE)
  expect_match(uiText, "providerRegistryRowDoubleClick", fixed = TRUE)
  expect_match(uiText, "#providerRegistryTable", fixed = TRUE)
  expect_match(uiText, "width: 100% !important", fixed = TRUE)
  expect_match(uiText, "height: 36px", fixed = TRUE)
  expect_false(grepl("Double-click a provider row to edit its settings.", uiText, fixed = TRUE))
  expect_match(uiText, "Active provider", fixed = TRUE)
  expect_match(uiText, "Developer diagnostics", fixed = TRUE)
  expect_false(grepl("editProviderProfileBtn", uiText, fixed = TRUE))
  expect_false(grepl("showProviderSetupBtn", uiText, fixed = TRUE))
})

test_that("developer diagnostics are left out of the UI unless developer mode is shown", {
  withr::local_envvar(WMFM_SHOW_DEVELOPER_MODE = NA)
  uiText = renderedAppUi()

  expect_match(uiText, "Active provider", fixed = TRUE)
  expect_false(grepl("Developer diagnostics", uiText, fixed = TRUE))
})

test_that("Claude credential guidance references ANTHROPIC_API_KEY without revealing values", {
  withr::local_envvar(list(ANTHROPIC_API_KEY = "very-secret-token"), .local_envir = parent.frame())

  guidance = paste(buildProviderCredentialGuidance("claude"), collapse = "\n")
  statusText = paste(buildProviderCredentialStatusLines("claude"), collapse = "\n")

  expect_match(guidance, "ANTHROPIC_API_KEY", fixed = TRUE)
  expect_match(statusText, "ANTHROPIC_API_KEY", fixed = TRUE)
  expect_false(grepl("very-secret-token", guidance, fixed = TRUE))
  expect_false(grepl("very-secret-token", statusText, fixed = TRUE))
})

test_that("missing Claude credentials produce clear missing status", {
  withr::local_envvar(list(ANTHROPIC_API_KEY = ""), .local_envir = parent.frame())

  statusText = paste(buildProviderCredentialStatusLines("claude"), collapse = "\n")

  expect_match(statusText, "Credential status: missing", fixed = TRUE)
  expect_match(statusText, "environment variable ANTHROPIC_API_KEY", fixed = TRUE)
})

test_that("Ollama guidance clearly states no API key is required", {
  guidance = paste(buildProviderCredentialGuidance("ollama"), collapse = "\n")

  expect_match(guidance, "does not require an API key", fixed = TRUE)
  expect_match(guidance, "reachable Ollama base URL", fixed = TRUE)
})

test_that("provider settings UI no longer includes provider switch password input", {
  uiText = renderedAppUi()

  expect_false(grepl("providerSwitchPassword", uiText, fixed = TRUE))
  expect_false(grepl("Password required to switch/save Claude", uiText, fixed = TRUE))
})

test_that("provider settings UI uses compact info help and no apply button", {
  html = renderedAppUi()

  expect_match(html, "Provider settings", fixed = TRUE)
  expect_no_match(html, "Chat provider", fixed = TRUE)
  expect_no_match(html, "Provider config (local, non-secret)", fixed = TRUE)
  expect_match(html, "class=\"wmfm-provider-settings-info\"", fixed = TRUE)
  expect_match(html, "<summary", fixed = TRUE)
  expect_match(html, "fa-circle-info", fixed = TRUE)
  expect_match(html, "API keys are not shown here and are never stored", fixed = TRUE)
  expect_match(html, "Provider settings information", fixed = TRUE)
  expect_match(html, "Active provider", fixed = TRUE)
  expect_match(html, "ANTHROPIC_API_KEY", fixed = TRUE)
  expect_false(grepl("Current provider:", html, fixed = TRUE))
  expect_false(grepl("applyChatProviderBtn", html, fixed = TRUE))
  expect_false(grepl("Apply provider", html, fixed = TRUE))
})

test_that("explanation provenance text includes provider and hh:mm:ss time", {
  txt = buildExplanationProvenanceText(
    providerLabel = "Ollama",
    modelName = "gpt-oss",
    generatedAt = as.POSIXct("2026-05-22 09:10:11", tz = "UTC")
  )

  expect_identical(txt, "Explanation generated by Ollama (gpt-oss) at 09:10:11")
})

test_that("optional follow-up placeholder is neutral and visually subdued", {
  uiText = renderedAppUi()

  expect_match(uiText, "Optional: ask a follow-up question about this fitted model.", fixed = TRUE)
  expect_match(uiText, "#modelFollowupQuestion::placeholder", fixed = TRUE)
  expect_match(uiText, "color: #9aa0a6", fixed = TRUE)
})

test_that("explanation prompt diagnostics rely on accordion title styling", {
  localWmfmAppTestEnv()
  withr::local_envvar(
    WMFM_SHOW_DEVELOPER_MODE = "1",
    WMFM_DEVELOPER_MODE_PASSWORD_HASH = makeDeveloperModePasswordHash("pw")
  )

  withAppTestServer({
    session$setInputs(developerModeToggle = TRUE)
    session$setInputs(developerModePassword = "pw")
    session$setInputs(confirmDeveloperModeUnlockBtn = 1L)
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    appTestFit(session, "Exam ~ Test")
    session$setInputs(generateModelExplanationBtn = 1L)

    html = paste(unlist(output$model_explanation), collapse = " ")
    expect_match(html, "explanation_prompt_diagnostics", fixed = TRUE)
    expect_match(html, "Explanation prompt diagnostics", fixed = TRUE)
    expect_match(html, "wmfm-explanation-helper-box", fixed = TRUE)
    expect_false(grepl("<strong>Explanation prompt diagnostics</strong>", html, fixed = TRUE))
  })
})

test_that("API keys are entered only in dialogs, never on the settings page", {
  uiText = renderedAppUi()

  expect_false(grepl("providerCredentialValue", uiText, fixed = TRUE))
  expect_false(grepl("providerProfileCredentialValue", uiText, fixed = TRUE))
  expect_false(grepl("Remove local credential", uiText, fixed = TRUE))
})

test_that("provider settings main UI is provider-object oriented", {
  html = renderedAppUi()

  expect_match(html, "Active provider", fixed = TRUE)
  expect_match(html, "id=\"providerRegistryTable\"", fixed = TRUE)
  expect_match(html, "id=\"addProviderProfileBtn\"", fixed = TRUE)
  expect_match(html, "id=\"removeProviderProfileBtn\"", fixed = TRUE)
  expect_match(html, "providerRegistryRowDoubleClick", fixed = TRUE)
  expect_match(html, "Advanced Ollama configuration", fixed = TRUE)
  expect_false(grepl("editProviderProfileBtn", html, fixed = TRUE))
  expect_false(grepl("showProviderSetupBtn", html, fixed = TRUE))
  expect_false(grepl("http://corrin.stat.auckland.ac.nz:11434", html, fixed = TRUE))
})

test_that("active provider selector uses provider profile identifiers", {
  tmpDir = tempfile("wmfm-provider-profile-active-")
  withr::local_options(list(wmfm.config_dir = tmpDir))

  profiles = list(
    normaliseWmfmProviderProfile(list(
      profileId = "local-ollama-one",
      displayName = "Local Ollama One",
      providerType = "ollama",
      apiUrl = "http://localhost:11434",
      defaultModel = "llama3.2"
    )),
    normaliseWmfmProviderProfile(list(
      profileId = "claude-work",
      displayName = "Claude Work",
      providerType = "claude",
      credentialSource = "envvar",
      credentialEnvVar = "ANTHROPIC_API_KEY"
    ))
  )

  writeWmfmProviderProfiles(profiles)
  saveNonSecretProviderConfig(list(activeProviderProfileId = "claude-work"))

  activeProfile = resolveWmfmActiveProviderProfile()
  providerConfig = resolveWmfmProviderConfig()
  choices = buildProviderProfileChoices()

  expect_identical(activeProfile$profileId, "claude-work")
  expect_identical(providerConfig$backend, "claude")
  expect_identical(providerConfig$activeProviderProfileId, "claude-work")
  expect_identical(unname(choices), c("local-ollama-one", "claude-work"))
  expect_identical(names(choices), c("Local Ollama One", "Claude Work"))
})

test_that("active Ollama provider profile supplies endpoint and model", {
  tmpDir = tempfile("wmfm-provider-profile-ollama-")
  withr::local_options(list(wmfm.config_dir = tmpDir))

  writeWmfmProviderProfiles(list(normaliseWmfmProviderProfile(list(
    profileId = "local-custom-ollama",
    displayName = "Custom Ollama",
    providerType = "ollama",
    apiUrl = "http://localhost:11434",
    defaultModel = "custom-model"
  ))))
  saveNonSecretProviderConfig(list(activeProviderProfileId = "local-custom-ollama"))

  providerConfig = resolveWmfmProviderConfig()

  expect_identical(providerConfig$backend, "ollama")
  expect_identical(providerConfig$ollamaBaseUrl, "http://localhost:11434")
  expect_identical(providerConfig$ollamaModel, "custom-model")
  expect_identical(providerConfig$activeProviderProfileId, "local-custom-ollama")
})

test_that("provider settings UI active selector is profile based", {
  tmpDir = tempfile("wmfm-provider-profile-selector-")
  withr::local_options(list(wmfm.config_dir = tmpDir))

  html = renderedAppUi()
  selector = regmatches(html, regexpr("<select id=\"providerConfig_backend\"[\\s\\S]*?</select>", html, perl = TRUE))
  activeId = resolveWmfmActiveProviderProfile()$profileId

  expect_length(selector, 1)
  for (profileId in unname(buildProviderProfileChoices())) {
    expect_match(selector, paste0("value=\"", profileId, "\""), fixed = TRUE)
  }
  expect_match(selector, paste0("value=\"", activeId, "\" selected"), fixed = TRUE)
})

test_that("provider registry panel uses a rounded full-width table container", {
  uiText = renderedAppUi()

  expect_match(uiText, "border-radius: 18px", fixed = TRUE)
  expect_match(uiText, "width: 100%;", fixed = TRUE)
  expect_match(uiText, "width: 100% !important;", fixed = TRUE)
  expect_match(uiText, "table-layout: fixed", fixed = TRUE)
  expect_match(uiText, "max-width: none", fixed = TRUE)
  expect_false(grepl("max-width: 920px", uiText, fixed = TRUE))
  expect_false(grepl("wmfm-provider-registry-help", uiText, fixed = TRUE))
})

test_that("provider registry actions are integrated with consistent button sizing", {
  uiText = renderedAppUi()

  expect_match(uiText, "border-top: 1px solid #e1e1e1", fixed = TRUE)
  expect_match(uiText, "font-family: ui-monospace", fixed = TRUE)
  expect_match(uiText, "min-width: 28px", fixed = TRUE)
  expect_match(uiText, "min-height: 28px", fixed = TRUE)
  expect_match(uiText, "min-height: 34px", fixed = TRUE)
})
