plotLayerGeoms = function(plot) {
  vapply(plot$layers, function(layer) class(layer$geom)[1], character(1))
}

testthat::test_that("the smoother needs at least 10 distinct fitted values", {
  testthat::expect_false(hasEnoughFittedValuesForSmoother(rep(c(1, 2, 3), 20)))
  testthat::expect_true(hasEnoughFittedValuesForSmoother(seq_len(10)))
  testthat::expect_false(hasEnoughFittedValuesForSmoother(c(seq_len(9), NA, Inf)))
})

testthat::test_that("factor-only models get no smoother and no warnings", {
  df = data.frame(
    y = c(5, 6, 7, 9, 10, 11, 4, 5, 6, 8, 9, 10),
    g = factor(rep(c("a", "b", "c"), each = 4))
  )
  m = stats::lm(y ~ g, data = df)

  for (plotType in c("observedFitted", "residualFitted")) {
    plot = plotModelPlot(m, plotType = plotType)
    testthat::expect_false("GeomSmooth" %in% plotLayerGeoms(plot), info = plotType)
    testthat::expect_no_warning(ggplot2::ggplot_build(plot))
  }
})

testthat::test_that("numeric predictors get a loess smoother without console messages", {
  set.seed(1)
  df = data.frame(x = seq_len(30))
  df$y = 2 * df$x + stats::rnorm(30)
  m = stats::lm(y ~ x, data = df)

  plot = plotModelPlot(m, plotType = "residualFitted")
  testthat::expect_true("GeomSmooth" %in% plotLayerGeoms(plot))
  testthat::expect_no_message(ggplot2::ggplot_build(plot))

  testthat::expect_false(
    "GeomSmooth" %in% plotLayerGeoms(plotModelPlot(m, "residualFitted", showSmoothTrend = FALSE))
  )
})

testthat::test_that("the downloaded script adds the smoother under the same rule", {
  lines = renderAnalysisRecipeSmootherLines()
  testthat::expect_true(any(grepl(">= 10", lines, fixed = TRUE)))

  # The generated code runs and matches the app's decision.
  for (fittedValues in list(rep(c(1, 2, 3), 4), seq_len(12) + 0.5)) {
    env = new.env()
    env$modelPlotData = data.frame(fitted = fittedValues, residual = 0)
    env$modelPlot = ggplot2::ggplot(env$modelPlotData, ggplot2::aes(fitted, residual))
    env$geom_smooth = ggplot2::geom_smooth
    eval(parse(text = lines), envir = env)

    testthat::expect_identical(
      "GeomSmooth" %in% plotLayerGeoms(env$modelPlot),
      hasEnoughFittedValuesForSmoother(fittedValues)
    )
  }
})
