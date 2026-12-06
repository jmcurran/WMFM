fileModeOctal = function(path) {
  format(file.info(path)$mode)
}

test_that("a saved credential can be read back and the umask is restored", {
  tmpDir = withr::local_tempdir()
  withr::local_options(list(wmfm.config_dir = file.path(tmpDir, "wmfm")))
  withr::local_envvar(WMFM_DEPLOYED_APP = "0", WMFM_ALLOW_CONFIG_CREDENTIALS = "")

  umaskBefore = Sys.umask()
  writeWmfmConfigCredential("claude", "test-key-not-real")

  expect_identical(Sys.umask(), umaskBefore)
  expect_identical(readWmfmConfigCredential("claude"), "test-key-not-real")
})

test_that("the config file and directory are readable only by their owner", {
  testthat::skip_on_os("windows")

  tmpDir = withr::local_tempdir()
  configDir = file.path(tmpDir, "wmfm")
  withr::local_options(list(wmfm.config_dir = configDir))
  withr::local_envvar(WMFM_DEPLOYED_APP = "0", WMFM_ALLOW_CONFIG_CREDENTIALS = "")

  writeWmfmConfigCredential("claude", "test-key-not-real")

  expect_identical(fileModeOctal(wmfmConfigPath()), "600")
  expect_identical(fileModeOctal(configDir), "700")

  writeWmfmConfig(list(backend = "ollama"))
  expect_identical(fileModeOctal(wmfmConfigPath()), "600")
})

test_that("an existing world-readable config file is tightened on the next write", {
  testthat::skip_on_os("windows")

  tmpDir = withr::local_tempdir()
  withr::local_options(list(wmfm.config_dir = tmpDir))
  withr::local_envvar(WMFM_DEPLOYED_APP = "0", WMFM_ALLOW_CONFIG_CREDENTIALS = "")

  configPath = wmfmConfigPath()
  writeLines("{}", configPath)
  Sys.chmod(configPath, mode = "0644", use_umask = FALSE)
  expect_identical(fileModeOctal(configPath), "644")

  writeWmfmConfigCredential("claude", "test-key-not-real")

  expect_identical(fileModeOctal(configPath), "600")
})

test_that("editWmfmConfig creates a private file", {
  testthat::skip_on_os("windows")

  tmpDir = withr::local_tempdir()
  withr::local_options(list(wmfm.config_dir = file.path(tmpDir, "wmfm")))

  path = editWmfmConfig(editor = function(...) invisible(NULL))

  expect_identical(fileModeOctal(path), "600")
})
