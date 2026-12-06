localClearDeploymentSignals = function(env = parent.frame()) {
  withr::local_envvar(
    WMFM_DEPLOYED_APP = NA,
    SHINY_PORT = NA,
    SHINY_SERVER_VERSION = NA,
    RSTUDIO_PRODUCT = NA,
    POSIT_PRODUCT = NA,
    R_CONFIG_ACTIVE = NA,
    CI = NA,
    .local_envir = env
  )
  withr::local_options(wmfm.deployed_app = NULL, .local_envir = env)
}

testthat::test_that("with no signals WMFM counts as a desktop app", {
  localClearDeploymentSignals()

  testthat::expect_false(isWmfmDeployedApp())
  testthat::expect_identical(wmfmDeploymentSignal()$signal, NA_character_)
})

testthat::test_that("CI runners and RStudio Desktop are not treated as deployed", {
  localClearDeploymentSignals()

  withr::local_envvar(CI = "true")
  testthat::expect_false(isWmfmDeployedApp())

  withr::local_envvar(RSTUDIO_PRODUCT = "DESKTOP")
  testthat::expect_false(isWmfmDeployedApp())

  withr::local_envvar(RSTUDIO_PRODUCT = "WORKBENCH", R_CONFIG_ACTIVE = "default")
  testthat::expect_false(isWmfmDeployedApp())
})

testthat::test_that("server platforms are recognised", {
  signals = list(
    SHINY_PORT = c(SHINY_PORT = "3838"),
    SHINY_SERVER_VERSION = c(SHINY_SERVER_VERSION = "1.5.20"),
    RSTUDIO_PRODUCT = c(RSTUDIO_PRODUCT = "CONNECT"),
    POSIT_PRODUCT = c(POSIT_PRODUCT = "connect"),
    R_CONFIG_ACTIVE = c(R_CONFIG_ACTIVE = "shinyapps")
  )

  for (name in names(signals)) {
    localClearDeploymentSignals()
    withr::with_envvar(signals[[name]], {
      deployment = wmfmDeploymentSignal()
      testthat::expect_true(deployment$deployed, info = name)
      testthat::expect_identical(deployment$signal, name)
    })
  }
})

testthat::test_that("the explicit setting overrides automatic detection", {
  localClearDeploymentSignals()

  withr::local_envvar(SHINY_PORT = "3838", WMFM_DEPLOYED_APP = "0")
  testthat::expect_false(isWmfmDeployedApp())

  withr::local_envvar(SHINY_PORT = NA, WMFM_DEPLOYED_APP = NA)
  withr::local_options(wmfm.deployed_app = TRUE)
  testthat::expect_identical(wmfmDeploymentSignal()$signal, "wmfm.deployed_app")
  testthat::expect_true(isWmfmDeployedApp())
})

testthat::test_that("the start-up message reports the mode and how it was decided", {
  deployed = wmfmDeploymentStartupMessage(
    deployment = list(deployed = TRUE, signal = "SHINY_PORT"),
    isInteractive = FALSE
  )
  testthat::expect_match(deployed, "deployed app (detected from SHINY_PORT)", fixed = TRUE)

  serverDesktop = wmfmDeploymentStartupMessage(
    deployment = list(deployed = FALSE, signal = NA_character_),
    isInteractive = FALSE
  )
  testthat::expect_match(serverDesktop, "WMFM_DEPLOYED_APP=1", fixed = TRUE)

  testthat::expect_null(wmfmDeploymentStartupMessage(
    deployment = list(deployed = FALSE, signal = NA_character_),
    isInteractive = TRUE
  ))
})

testthat::test_that("runWMFMApp() writes the start-up message", {
  localClearDeploymentSignals()
  withr::local_envvar(WMFM_DEPLOYED_APP = "1")

  testthat::expect_message(runWMFMApp(), "deployed app")
})
