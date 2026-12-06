# End-to-end tests for the provider registry in Settings: adding, editing and
# removing provider profiles, and storing API keys. Helpers are in
# helper-app-server.R.

testKey = "sk-test-not-a-real-key-1234"

appTestProfileNamed = function(name) {
  for (profile in readWmfmProviderProfiles()) {
    profile = normaliseWmfmProviderProfile(profile)
    if (identical(profile$displayName, name)) {
      return(profile)
    }
  }
  NULL
}

test_that("a provider can be added, edited and removed", {
  state = localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(addProviderProfileBtn = 1L)
    addDialog = appTestModal(state, "id=\"providerProfileType\"")
    expect_match(addDialog, "API key, if this provider requires one", fixed = TRUE)
    expect_match(addDialog, "Add or replace API key", fixed = TRUE)
    expect_match(addDialog, "input.providerProfileType != &#39;ollama&#39;|input.providerProfileType != 'ollama'")
    expect_no_match(addDialog, "Remove API key", fixed = TRUE)

    session$setInputs(
      providerProfileId = "",
      providerProfileType = "claude",
      providerProfileName = "Claude Work",
      providerProfileCredentialValue = testKey
    )
    session$setInputs(saveProviderProfileBtn = 1L)
    expect_identical(rv$providerConfigSaveStatus, "Added provider Claude Work.")

    added = appTestProfileNamed("Claude Work")
    expect_false(is.null(added))
    expect_identical(added$providerType, "claude")
    profileCount = length(readWmfmProviderProfiles())

    # Double-clicking the new row opens it for editing.
    session$setInputs(providerRegistryRowDoubleClick = profileCount)
    editDialog = appTestModal(state, added$profileId)
    expect_match(editDialog, "Claude Work", fixed = TRUE)

    session$setInputs(
      providerProfileId = added$profileId,
      providerProfileName = "Claude Home",
      providerProfileCredentialValue = ""
    )
    session$setInputs(saveProviderProfileBtn = 2L)
    expect_identical(rv$providerConfigSaveStatus, "Updated provider Claude Home.")
    expect_length(readWmfmProviderProfiles(), profileCount)
    expect_null(appTestProfileNamed("Claude Work"))

    session$setInputs(providerConfig_backend = added$profileId)
    session$setInputs(removeProviderProfileBtn = 1L)
    expect_match(appTestModal(state, "confirmRemoveProviderProfileBtn"), "Claude Home", fixed = TRUE)
    session$setInputs(confirmRemoveProviderProfileBtn = 1L)
    expect_null(appTestProfileNamed("Claude Home"))
    expect_length(readWmfmProviderProfiles(), profileCount - 1L)
  })

  # The key was stored for local use but is never shown back.
  expect_true(hasWmfmProviderCredentials("claude"))
  shown = c(appTestNotifications(state), state$modals)
  expect_false(any(grepl(testKey, shown, fixed = TRUE)))
})

test_that("the last provider can't be removed", {
  state = localWmfmAppTestEnv()

  withAppTestServer({
    while (length(readWmfmProviderProfiles()) > 1) {
      profiles = readWmfmProviderProfiles()
      writeWmfmProviderProfiles(profiles[-length(profiles)])
    }
    session$setInputs(removeProviderProfileBtn = 1L)
    expect_length(readWmfmProviderProfiles(), 1)
  })

  expect_match(appTestNotifications(state, "warning"), "at least one configured provider", fixed = TRUE, all = FALSE)
})

test_that("an API key saved from the setup dialog is stored but never shown", {
  state = localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(providerConfig_backend = "claude-anthropic")
    session$setInputs(providerCredentialValue = "   ")
    session$setInputs(saveProviderCredentialBtn = 1L)
    expect_false(hasWmfmProviderCredentials("claude"))

    session$setInputs(providerCredentialValue = testKey)
    session$setInputs(saveProviderCredentialBtn = 2L)
    expect_identical(rv$providerConfigSaveStatus, "Saved local credential for claude in the WMFM user config file.")
  })

  expect_true(hasWmfmProviderCredentials("claude"))
  expect_match(appTestNotifications(state, "warning"), "Enter an API key", fixed = TRUE, all = FALSE)
  shown = c(appTestNotifications(state), state$modals)
  expect_false(any(grepl(testKey, shown, fixed = TRUE)))
})

test_that("an API key is not asked for Ollama", {
  state = localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(providerConfig_backend = "ollama-local")
    session$setInputs(providerCredentialValue = testKey)
    session$setInputs(saveProviderCredentialBtn = 1L)
  })

  expect_match(appTestNotifications(state), "does not require an API key", fixed = TRUE, all = FALSE)
  expect_null(readWmfmRawConfig()$credentials)
})

test_that("a deployed app does not let browser users add providers or store keys", {
  state = localWmfmAppTestEnv()
  withr::local_envvar(WMFM_DEPLOYED_APP = "1")
  profilesBefore = readWmfmProviderProfiles()

  withAppTestServer({
    session$setInputs(addProviderProfileBtn = 1L)
    session$setInputs(
      providerProfileId = "",
      providerProfileType = "claude",
      providerProfileName = "Sneaky",
      providerProfileCredentialValue = testKey
    )
    session$setInputs(saveProviderProfileBtn = 1L)
    expect_null(appTestProfileNamed("Sneaky"))
  })

  expect_identical(readWmfmProviderProfiles(), profilesBefore)
  expect_false(hasWmfmProviderCredentials("claude"))
  expect_false(any(grepl("Add or replace API key", state$modals, fixed = TRUE)))
})
