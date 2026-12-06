testthat::test_that("developer mode status helpers distinguish locked and unlocked states", {
  testthat::expect_identical(
    buildDeveloperModeStatus(FALSE),
    "Developer mode is locked."
  )
  testthat::expect_identical(
    buildDeveloperModeStatus(TRUE),
    "Developer mode is unlocked."
  )
})

testthat::test_that("developer mode UI is hidden unless explicitly enabled", {
  withr::local_envvar(list(WMFM_SHOW_DEVELOPER_MODE = ""), .local_envir = parent.frame())
  html = as.character(appUI())

  testthat::expect_false(grepl("Developer mode:", html, fixed = TRUE))
  testthat::expect_false(grepl("developerModeToggle", html, fixed = TRUE))
  testthat::expect_match(html, "Provider settings", fixed = TRUE)
})

testthat::test_that("developer mode UI uses an opt-in styled toggle", {
  withr::local_envvar(WMFM_SHOW_DEVELOPER_MODE = "")
  testthat::expect_false(grepl("developerModeToggle", renderedAppUi(), fixed = TRUE))

  withr::local_envvar(WMFM_SHOW_DEVELOPER_MODE = "1")
  html = renderedAppUi()

  testthat::expect_match(html, "developerModeToggle", fixed = TRUE)
  testthat::expect_match(html, "wmfm-developer-mode-toggle-row", fixed = TRUE)
  testthat::expect_match(html, "wmfm-developer-mode-switch", fixed = TRUE)
  testthat::expect_match(html, "wmfm-developer-mode-slider", fixed = TRUE)
  testthat::expect_match(html, "background-color: #d9534f", fixed = TRUE)
  testthat::expect_match(html, "background-color: #2e7d32", fixed = TRUE)
  testthat::expect_false(grepl("Developer mode exposes diagnostic controls", html, fixed = TRUE))
})

# Unlocking with the password, and every new session starting locked, are
# tested in test-app-server-flows-model-page.R.
