# The downloaded analysis script reproduces the predictions and contrasts the
# app computed. Each test runs the generated code and compares its numbers with
# the app's own calculation.

recipeChunkCode = function(chunk) {
  chunk[!grepl("^```", chunk)]
}

runRecipeCode = function(codeLines, model) {
  env = new.env(parent = globalenv())
  env$modelFit = model
  eval(parse(text = codeLines), envir = env)
  env
}

followupPredictionPayload = function(model, question) {
  payload = classifyAndRouteModelFollowupQuestion(question, model = model)
  enrichFollowupPayloadWithLmPrediction(model = model, followupPayload = payload)
}

recipeMtcarsData = function() {
  data = mtcars
  data$cyl = factor(data$cyl)
  data
}

test_that("a linear-model prediction on a log response is back-transformed as in the app", {
  model = lm(log(mpg) ~ wt + cyl, data = recipeMtcarsData())
  payload = followupPredictionPayload(
    model,
    "Give a prediction interval for mpg of a car with wt = 3 and cyl = 6."
  )
  result = payload$predictionResult
  expect_identical(result$status, "ok")

  recipe = addAnalysisRecipeQuestionPredictions(
    buildAnalysisRecipeFromFit(model, dataSource = "package"),
    model = model,
    followupPayload = payload
  )
  expect_length(recipe$sections$predictions, 1)

  chunk = renderAnalysisRecipePredictionChunk(recipe, recipe$sections$predictions[[1]], 1)
  code = recipeChunkCode(chunk)
  expect_true(any(grepl("^# Question: Give a prediction interval", code)))
  expect_true("exp(meanInterval)" %in% code)
  expect_true("exp(predictionInterval)" %in% code)

  env = runRecipeCode(code, model)
  expect_equal(
    unname(exp(env$meanInterval[1, ])),
    c(result$confidenceInterval$fit, result$confidenceInterval$lwr, result$confidenceInterval$upr)
  )
  expect_equal(
    unname(exp(env$predictionInterval[1, ])),
    c(result$predictionInterval$fit, result$predictionInterval$lwr, result$predictionInterval$upr)
  )
})

test_that("a Poisson prediction is built on the link scale as in the app", {
  model = glm(breaks ~ wool + tension, family = poisson, data = warpbreaks)
  payload = followupPredictionPayload(
    model,
    "What is the expected number of breaks for wool = A and tension = M?"
  )
  result = payload$predictionResult
  expect_identical(result$status, "ok")

  recipe = addAnalysisRecipeQuestionPredictions(
    buildAnalysisRecipeFromFit(model, dataSource = "package"),
    model = model,
    followupPayload = payload
  )
  chunk = renderAnalysisRecipePredictionChunk(recipe, recipe$sections$predictions[[1]], 1)
  env = runRecipeCode(recipeChunkCode(chunk), model)

  expect_equal(
    unname(unlist(env$predictionResult[1, ])),
    c(result$confidenceInterval$fit, result$confidenceInterval$lwr, result$confidenceInterval$upr)
  )
})

test_that("an odds-scale GLM prediction exponentiates the link-scale interval", {
  recipe = newAnalysisRecipe(
    data = list(source = "package"),
    preparation = list(),
    model = list(formula = "y ~ x", modelType = "logistic", response = "y", predictors = "x")
  )
  recipe = addAnalysisRecipePrediction(recipe, "Odds?", list(x = 2), scale = "odds")
  rendered = renderAnalysisRecipeDynamicQuarto(recipe)

  expect_true(any(grepl("toReportedScale = exp", rendered, fixed = TRUE)))
})

test_that("a research-question prediction is recorded as well as the follow-up one", {
  model = lm(mpg ~ wt, data = mtcars)
  recipe = addAnalysisRecipeQuestionPredictions(
    buildAnalysisRecipeFromFit(model, dataSource = "package"),
    model = model,
    researchQuestion = "What is the predicted mpg for a car with wt = 3?",
    followupPayload = followupPredictionPayload(model, "What is the predicted mpg when wt = 4?")
  )

  questions = vapply(recipe$sections$predictions, `[[`, character(1), "question")
  expect_identical(
    questions,
    c("What is the predicted mpg for a car with wt = 3?", "What is the predicted mpg when wt = 4?")
  )
})

test_that("predictions the app could not compute are left out of the script", {
  model = lm(mpg ~ wt + hp, data = mtcars)
  recipe = buildAnalysisRecipeFromFit(model, dataSource = "package")

  missingValues = followupPredictionPayload(model, "What is the predicted mpg when wt = 3?")
  expect_false(identical(missingValues$predictionResult$status, "ok"))
  notPrediction = followupPredictionPayload(model, "Is weight related to mpg?")

  expect_identical(
    addAnalysisRecipeQuestionPredictions(recipe, model, "", missingValues),
    recipe
  )
  expect_identical(
    addAnalysisRecipeQuestionPredictions(recipe, model, "", notPrediction),
    recipe
  )
})

test_that("contrast code reproduces computeFactorOnlyContrast()", {
  cases = list(
    list(
      model = lm(breaks ~ wool + tension, data = warpbreaks),
      ciType = "standard", hcType = "HC0", ratio = NULL
    ),
    list(
      model = lm(log(breaks) ~ wool + tension, data = warpbreaks),
      ciType = "sandwich", hcType = "HC0", ratio = "exp(contrastResult)"
    ),
    list(
      model = glm(breaks ~ wool + tension, family = poisson, data = warpbreaks),
      ciType = "sandwich", hcType = "HC3", ratio = "exp(contrastResult)"
    )
  )

  for (case in cases) {
    model = case$model
    built = buildContrastNewData(model.frame(model), c("wool", "tension"), "tension", list(wool = "B"))
    weights = c(0.5, 0.5, -1)

    appResult = computeFactorOnlyContrast(
      model, built$newData, weights,
      ciType = case$ciType, hcType = case$hcType
    )
    code = buildAnalysisRecipeContrastCode(
      model, built$newData, weights,
      label = "tension: avg(L, M) - avg(H)",
      ciType = case$ciType, hcType = case$hcType
    )
    env = runRecipeCode(code, model)

    expect_equal(
      unname(unlist(env$contrastResult[1, ])),
      c(appResult$estEta, appResult$lowerEta, appResult$upperEta)
    )
    if (is.null(case$ratio)) {
      expect_false(any(grepl("exp(", code, fixed = TRUE)))
    } else {
      expect_true(case$ratio %in% code)
    }
  }
})

test_that("computing the same contrast twice records it once", {
  model = lm(breaks ~ tension, data = warpbreaks)
  built = buildContrastNewData(model.frame(model), "tension", "tension", list())
  code = buildAnalysisRecipeContrastCode(model, built$newData, c(1, -1, 0), "tension: L - M")
  otherCode = buildAnalysisRecipeContrastCode(model, built$newData, c(0, 1, -1), "tension: M - H")

  recipe = buildAnalysisRecipeFromFit(model, dataSource = "package")
  recipe = addAnalysisRecipeContrast(recipe, "tension: L - M", code)
  recipe = addAnalysisRecipeContrast(recipe, "tension: L - M", code)
  recipe = addAnalysisRecipeContrast(recipe, "tension: M - H", otherCode)

  expect_length(recipe$sections$contrasts, 2)
})

test_that("data frames in the script keep non-syntactic names and factor levels", {
  lines = renderAnalysisRecipeDataFrameLines(
    "predictionData",
    list(`study group` = factor("b", levels = c("a", "b")), hours = 2.5)
  )
  expect_identical(lines[2], "  `study group` = factor(\"b\", levels = c(\"a\", \"b\")),")
  expect_true("  check.names = FALSE" %in% lines)

  values = eval(parse(text = lines))
  expect_identical(names(values), c("study group", "hours"))
  expect_identical(levels(values[["study group"]]), c("a", "b"))
})

test_that("supported response back-transformations write the matching R code", {
  expect_identical(analysisRecipeInverseExpression("exp", valueText = "x"), "exp(x)")
  expect_identical(analysisRecipeInverseExpression("power10", valueText = "x"), "10^x")
  expect_identical(analysisRecipeInverseExpression("square", valueText = "x"), "x^2")
  expect_identical(
    analysisRecipeInverseExpression("subtractFromConstant", list(constant = 100), "x"),
    "100 - x"
  )
  expect_null(analysisRecipeInverseExpression("addConstant", list(), "x"))
  expect_null(analysisRecipeInverseExpression("unknown", valueText = "x"))
})

test_that("the app records follow-up predictions and computed contrasts in the recipe", {
  localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    session$setInputs(modelFollowupQuestion = "What is the predicted Exam mark when Attend = Yes?")
    suppressWarnings(appTestFit(session, "Exam ~ Attend"))

    predictions = rv$analysisRecipe$sections$predictions
    expect_length(predictions, 1)
    expect_identical(predictions[[1]]$newData$Attend, "Yes")

    session$setInputs(
      contrastType = "pairwise",
      contrastFactor = "Attend",
      contrastCiType = "standard",
      contrastLevel1 = "Yes",
      contrastLevel2 = "No"
    )
    session$setInputs(addContrastBtn = 1L)
    session$setInputs(computeContrastsBtn = 1L)
    session$setInputs(computeContrastsBtn = 2L)

    contrasts = rv$analysisRecipe$sections$contrasts
    expect_length(contrasts, 1)
    expect_identical(contrasts[[1]]$label, "Attend: No - Yes")

    rendered = paste(renderAnalysisRecipeCoreQuarto(rv$analysisRecipe), collapse = "\n")
    expect_match(rendered, "# Predictions", fixed = TRUE)
    expect_match(rendered, "# Contrasts", fixed = TRUE)
  })
})
