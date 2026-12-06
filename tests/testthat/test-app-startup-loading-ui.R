# Checks on the rendered UI (what the browser receives). Startup behaviour
# itself is tested by driving the server in test-app-server-flows-*.R.

test_that("startup data choices show loading placeholders", {
  uiText = renderedAppUi()

  expect_match(uiText, "Loading examples...", fixed = TRUE)
  expect_match(uiText, "Loading packages...", fixed = TRUE)
  expect_match(uiText, "Loading datasets...", fixed = TRUE)
})

test_that("model outputs use direct tabs without a duplicate summary-table header", {
  uiText = renderedAppUi()

  expect_match(uiText, "Model outputs", fixed = TRUE)
  expect_match(uiText, "id=\"model_output_tabs\"", fixed = TRUE)
  expect_false(grepl("Summary table", uiText, fixed = TRUE))
  expect_false(grepl("id=\"model_outputs\"", uiText, fixed = TRUE))
  expect_false(grepl("Regression output", uiText, fixed = TRUE))
})

test_that("model type uses a compact selector", {
  uiText = renderedAppUi()

  expect_match(uiText, "<select id=\"model_type\"", fixed = TRUE)
  expect_false(grepl("shiny-input-radiogroup[^>]*id=\"model_type\"|id=\"model_type\"[^>]*shiny-input-radiogroup", uiText))
})

test_that("model formula section keeps validation message and expert checkbox visible", {
  uiText = renderedAppUi()

  expect_match(uiText, "<h5>Model formula</h5>", fixed = TRUE)
  expect_match(uiText, "id=\"formula_status\" class=\"shiny-html-output", fixed = TRUE)
  expect_match(uiText, "id=\"expert_mode\" type=\"checkbox\"", fixed = TRUE)
  expect_match(uiText, "Use compact interaction formula", fixed = TRUE)
  expect_match(uiText, "\\.tab-content", perl = TRUE)
  expect_match(uiText, "overflow: visible", fixed = TRUE)
  expect_equal(lengths(regmatches(uiText, gregexpr("id=\"formula_text\"", uiText, fixed = TRUE))), 1)
})

test_that("model tab scrolls normally and uses responsive fit-control grid", {
  uiText = renderedAppUi()

  expect_match(uiText, "html, body", fixed = TRUE)
  expect_match(uiText, "min-height: 100%;", fixed = TRUE)
  expect_match(uiText, "overflow-y: auto;", fixed = TRUE)
  expect_false(grepl("min-height: 100vh", uiText, fixed = TRUE))
  expect_match(uiText, "\\.wmfm-model-fit-buttons", perl = TRUE)
  expect_match(uiText, "display: grid", fixed = TRUE)
  expect_match(uiText, "grid-template-columns: repeat\\(2, minmax\\(0, auto\\)\\);", perl = TRUE)
  expect_match(uiText, "@media (max-width: 767px)", fixed = TRUE)
  expect_match(uiText, "grid-template-columns: 1fr", fixed = TRUE)
  expect_match(uiText, "gap: 8px", fixed = TRUE)
  expect_false(grepl("height: 8px", uiText, fixed = TRUE))
})
