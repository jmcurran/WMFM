testthat::test_that("the model formula wraps names in \\text so underscores are literal", {
  df = data.frame(
    exam_mark = c(50, 60, 70, 65, 80, 75),
    test_mark = c(10, 12, 15, 13, 18, 16)
  )
  m = stats::lm(exam_mark ~ test_mark, data = df)

  tex = buildModelFormulaTex(m)

  testthat::expect_match(tex, "\\mathrm{E}[\\text{exam_mark}_i \\mid \\text{test_mark}_i]", fixed = TRUE)
  testthat::expect_match(tex, "\\beta_1 \\times \\text{test_mark}_i", fixed = TRUE)
  testthat::expect_match(tex, "^\\$\\$\n")
})

testthat::test_that("factor levels become quoted indicator terms", {
  df = data.frame(
    y = c(1, 2, 3, 4, 5, 6),
    group = factor(c("a", "b", "c", "a", "b", "c"))
  )
  m = stats::lm(y ~ group, data = df)

  tex = buildModelFormulaTex(m)

  testthat::expect_match(tex, "\\beta_1 \\times \\mathbf{1}\\{ \\text{group}_i = \\text{\"b\"} \\}", fixed = TRUE)
  testthat::expect_match(tex, "\\beta_2 \\times \\mathbf{1}\\{ \\text{group}_i = \\text{\"c\"} \\}", fixed = TRUE)
})

testthat::test_that("logistic models use the logit link and long formulas use align*", {
  df = data.frame(
    pass = c(0, 1, 0, 1, 1, 0, 1, 1),
    x1 = c(1, 2, 3, 4, 5, 6, 7, 8),
    x2 = c(2, 1, 4, 3, 6, 5, 8, 7),
    x3 = c(1, 1, 2, 2, 3, 3, 4, 5)
  )
  m = suppressWarnings(stats::glm(pass ~ x1 + x2 + x3, family = stats::binomial, data = df))

  tex = buildModelFormulaTex(m)

  testthat::expect_match(tex, "\\operatorname{logit}(p_i) &= \\beta_0", fixed = TRUE)
  testthat::expect_match(tex, "\\begin{align*}", fixed = TRUE)
  testthat::expect_match(tex, " &+ \\beta_3 \\times \\text{x3}_i", fixed = TRUE)
})

testthat::test_that("interaction terms name both variables", {
  df = data.frame(
    y = c(1, 3, 2, 5, 4, 7, 6, 9),
    x = c(1, 2, 3, 4, 5, 6, 7, 8),
    g = factor(rep(c("no", "yes"), 4))
  )
  m = stats::lm(y ~ x * g, data = df)

  tex = buildModelFormulaTex(m)

  testthat::expect_match(
    tex,
    "\\beta_3 \\times \\text{x}_i \\times \\mathbf{1}\\{ \\text{g}_i = \\text{\"yes\"} \\}",
    fixed = TRUE
  )
})

testthat::test_that("column names can't inject markup or break out of \\text", {
  df = data.frame(
    y = c(1, 2, 3, 4, 5, 6),
    x = c(2, 1, 4, 3, 6, 5),
    check.names = FALSE
  )
  names(df) = c("y", "<img src=x onerror=alert(1)>}{x$")
  m = stats::lm(stats::reformulate(paste0("`", names(df)[2], "`"), response = "y"), data = df)

  tex = buildModelFormulaTex(m)
  testthat::expect_match(tex, "\\text{<img src=x onerror=alert(1)>x}_i", fixed = TRUE)

  testthat::expect_identical(formatModelFormulaTexText("a\\b{c}$"), "\\text{abc}")

  html = as.character(shiny::withMathJax(tex))
  testthat::expect_false(grepl("<img", html, fixed = TRUE))
  testthat::expect_match(html, "&lt;img src=x onerror=alert(1)&gt;", fixed = TRUE)
})

testthat::test_that("a factor with a non-syntactic name is still shown as a factor", {
  df = data.frame(
    y = c(1, 2, 3, 4, 5, 6),
    g = factor(c("a", "b", "a", "b", "a", "b")),
    check.names = FALSE
  )
  names(df) = c("y", "study group")
  m = stats::lm(y ~ `study group`, data = df)

  tex = buildModelFormulaTex(m)

  testthat::expect_match(tex, "\\text{study group}_i = \\text{\"b\"}", fixed = TRUE)
})
