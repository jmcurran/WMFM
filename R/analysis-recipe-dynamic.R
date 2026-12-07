#' Add a completed prediction to an analysis recipe
#'
#' @param recipe A `wmfmAnalysisRecipe` object.
#' @param question Character scalar containing the user's prediction question.
#' @param newData Named list or one-row data frame of predictor settings.
#' @param target Prediction target: `mean_response` or `individual_outcome`.
#' @param level Confidence level used for the interval.
#' @param scale Scale the app reported a GLM prediction on: `response` or
#'   `odds`. Ignored for linear models.
#' @param responseTransformation Optional description of an invertible
#'   transformed linear-model response, as returned by
#'   `getLmPredictionResponseTransformation()`. When supplied, the script
#'   back-transforms the intervals to the original response scale.
#' @param futureIntervalOmitted Logical; `TRUE` when the app also showed a
#'   GLM interval for a single future outcome that the script does not
#'   reproduce.
#'
#' @return An updated `wmfmAnalysisRecipe` object.
#'
#' @keywords internal
#' @noRd
addAnalysisRecipePrediction = function(
  recipe,
  question,
  newData,
  target = c("mean_response", "individual_outcome"),
  level = 0.95,
  scale = c("response", "odds"),
  responseTransformation = NULL,
  futureIntervalOmitted = FALSE
) {
  validateAnalysisRecipe(recipe)
  target = match.arg(target)
  scale = match.arg(scale)

  if (is.data.frame(newData)) {
    if (nrow(newData) != 1) {
      stop("Prediction recipe data must contain exactly one row.", call. = FALSE)
    }
    newData = as.list(newData[1, , drop = FALSE])
  }
  if (!is.list(newData) || is.null(names(newData)) || any(!nzchar(names(newData)))) {
    stop("Prediction recipe data must be a named list or one-row data frame.", call. = FALSE)
  }
  if (length(level) != 1 || is.na(level) || level <= 0 || level >= 1) {
    stop("Prediction confidence level must lie between 0 and 1.", call. = FALSE)
  }

  entry = list(
    question = as.character(question %||% ""),
    newData = newData,
    target = target,
    level = as.numeric(level),
    scale = scale,
    responseTransformation = responseTransformation,
    futureIntervalOmitted = isTRUE(futureIntervalOmitted)
  )
  predictions = recipe$sections$predictions %||% list()
  predictions[[length(predictions) + 1L]] = entry
  updateAnalysisRecipeSection(recipe, "predictions", predictions)
}

#' Add a prediction the app computed to an analysis recipe
#'
#' Converts a deterministic prediction result (from
#' `computeModelQuestionPrediction()`) into a recipe entry. Results that were
#' not computed (for example because predictor values were missing) leave the
#' recipe unchanged.
#'
#' @param recipe A `wmfmAnalysisRecipe` object.
#' @param predictionResult Prediction result list, or `NULL`.
#' @param question The question the prediction answered.
#'
#' @return An updated `wmfmAnalysisRecipe` object.
#'
#' @keywords internal
#' @noRd
addAnalysisRecipePredictionFromResult = function(recipe, predictionResult, question = "") {
  validateAnalysisRecipe(recipe)

  if (!is.list(predictionResult) || !identical(predictionResult$status, "ok")) {
    return(recipe)
  }

  newData = predictionResult$completedPredictorValues %||% list()
  if (length(newData) == 0 || is.null(names(newData))) {
    return(recipe)
  }

  isGlm = !identical(predictionResult$modelType %||% "lm", "lm")
  isIndividual = identical(predictionResult$predictionType, "individual_prediction_interval")

  responseTransformation = predictionResult$responseTransformation
  if (isGlm || !isTRUE(responseTransformation$available)) {
    responseTransformation = NULL
  }

  addAnalysisRecipePrediction(
    recipe = recipe,
    question = question,
    newData = newData,
    target = if (isIndividual && !isGlm) "individual_outcome" else "mean_response",
    level = predictionResult$confidenceInterval$level %||% 0.95,
    scale = if (isGlm && identical(predictionResult$responseScale, "odds")) "odds" else "response",
    responseTransformation = responseTransformation,
    futureIntervalOmitted = isGlm && is.list(predictionResult$predictionInterval)
  )
}

#' Add the research-question and follow-up predictions to an analysis recipe
#'
#' @param recipe A `wmfmAnalysisRecipe` object.
#' @param model The fitted model.
#' @param researchQuestion The student's research question.
#' @param followupPayload The routed and enriched follow-up question payload.
#'
#' @return An updated `wmfmAnalysisRecipe` object.
#'
#' @keywords internal
#' @noRd
addAnalysisRecipeQuestionPredictions = function(recipe, model, researchQuestion = "", followupPayload = NULL) {
  validateAnalysisRecipe(recipe)

  researchPayload = tryCatch(
    buildResearchQuestionPredictionPayload(
      model = model,
      researchQuestion = researchQuestion,
      includeQuestionRoute = FALSE
    ),
    error = function(e) NULL
  )

  for (payload in list(researchPayload, followupPayload)) {
    if (is.list(payload)) {
      recipe = addAnalysisRecipePredictionFromResult(
        recipe = recipe,
        predictionResult = payload$predictionResult,
        question = payload$originalText %||% ""
      )
    }
  }

  recipe
}

#' Replace the question predictions in an analysis recipe
#'
#' Used when the questions are edited after a fit: the predictions recorded
#' for the old questions are removed and those for the new ones added.
#'
#' @inheritParams addAnalysisRecipeQuestionPredictions
#'
#' @return An updated `wmfmAnalysisRecipe` object.
#'
#' @keywords internal
#' @noRd
replaceAnalysisRecipeQuestionPredictions = function(recipe, model, researchQuestion = "", followupPayload = NULL) {
  validateAnalysisRecipe(recipe)
  recipe = updateAnalysisRecipeSection(recipe, "predictions", list())
  addAnalysisRecipeQuestionPredictions(
    recipe = recipe,
    model = model,
    researchQuestion = researchQuestion,
    followupPayload = followupPayload
  )
}

#' Add a completed contrast to an analysis recipe
#'
#' A contrast whose code is identical to one already in the recipe is not
#' added again, so computing the same contrast twice gives one script section.
#'
#' @param recipe A `wmfmAnalysisRecipe` object.
#' @param label Character description of the contrast.
#' @param codeLines Deterministically generated R source lines reproducing the contrast.
#'
#' @return An updated `wmfmAnalysisRecipe` object.
#'
#' @keywords internal
#' @noRd
addAnalysisRecipeContrast = function(recipe, label, codeLines) {
  validateAnalysisRecipe(recipe)
  if (!is.character(codeLines) || length(codeLines) == 0 || anyNA(codeLines)) {
    stop("Contrast recipe code must be a non-empty character vector.", call. = FALSE)
  }

  contrasts = recipe$sections$contrasts %||% list()
  alreadyRecorded = any(vapply(
    contrasts,
    function(existing) identical(existing$codeLines, codeLines),
    logical(1)
  ))
  if (alreadyRecorded) {
    return(recipe)
  }

  entry = list(
    label = as.character(label %||% "Contrast"),
    codeLines = codeLines
  )
  contrasts[[length(contrasts) + 1L]] = entry
  updateAnalysisRecipeSection(recipe, "contrasts", contrasts)
}

#' Build the script code that reproduces one factor-only contrast
#'
#' Mirrors `computeFactorOnlyContrast()`: the contrast row is the weighted sum
#' of the design-matrix rows for `newData`, its standard error comes from the
#' standard or sandwich covariance matrix, and the interval uses a t critical
#' value for a linear model with standard errors and a normal one otherwise.
#' Log and logit GLMs, and linear models with a log or log10 response, add the
#' back-transformed ratio the app shows.
#'
#' @param model The fitted `lm` or `glm`.
#' @param newData Data frame whose rows define the conditions being contrasted.
#' @param weights Numeric contrast weights, one per row of `newData`.
#' @param label Description of the contrast, used as a comment.
#' @param ciType `standard` or `sandwich`.
#' @param hcType Sandwich type, used when `ciType` is `sandwich`.
#' @param level Confidence level.
#'
#' @return Character vector of R source lines.
#'
#' @keywords internal
#' @noRd
buildAnalysisRecipeContrastCode = function(
  model,
  newData,
  weights,
  label,
  ciType = "standard",
  hcType = "HC0",
  level = 0.95
) {
  isGlm = inherits(model, "glm")
  useT = !isGlm && identical(ciType, "standard")
  upperProbability = formatAnalysisRecipeNumber((1 + level) / 2)

  covarianceLine = if (identical(ciType, "sandwich")) {
    paste0(
      "contrastCovariance = sandwich::vcovHC(modelFit, type = ",
      encodeAnalysisRecipeString(hcType),
      ")"
    )
  } else {
    "contrastCovariance = vcov(modelFit)"
  }
  criticalLine = if (useT) {
    paste0("criticalValue = qt(", upperProbability, ", df = df.residual(modelFit))")
  } else {
    paste0("criticalValue = qnorm(", upperProbability, ")")
  }

  codeLines = c(
    paste0("# ", sanitiseAnalysisRecipeComment(label)),
    renderAnalysisRecipeDataFrameLines("contrastData", newData),
    paste0("contrastWeights = ", deparseAnalysisRecipeValue(as.numeric(weights))),
    "",
    "contrastMatrix = model.matrix(delete.response(terms(modelFit)), data = contrastData)",
    "contrastRow = drop(contrastWeights %*% contrastMatrix)",
    covarianceLine,
    criticalLine,
    "",
    "contrastEstimate = sum(contrastRow * coef(modelFit))",
    "contrastSe = sqrt(drop(contrastRow %*% contrastCovariance %*% contrastRow))",
    "contrastResult = data.frame(",
    "  estimate = contrastEstimate,",
    "  lower = contrastEstimate - criticalValue * contrastSe,",
    "  upper = contrastEstimate + criticalValue * contrastSe",
    ")",
    "contrastResult"
  )

  ratioLines = character(0)
  if (isGlm) {
    family = stats::family(model)
    if (identical(family$family, "poisson") && identical(family$link, "log")) {
      ratioLines = c("", "# Mean ratio", "exp(contrastResult)")
    } else if (identical(family$family, "binomial") && identical(family$link, "logit")) {
      ratioLines = c("", "# Odds ratio", "exp(contrastResult)")
    }
  } else {
    responseText = paste(deparse(stats::formula(model)[[2]]), collapse = "")
    respTransform = detectRespTransform(responseText) %||% "none"
    if (identical(respTransform, "log")) {
      ratioLines = c("", "# Ratio of typical means on the original scale", "exp(contrastResult)")
    } else if (identical(respTransform, "log10")) {
      ratioLines = c("", "# Ratio of typical means on the original scale", "10^contrastResult")
    }
  }

  c(codeLines, ratioLines)
}

#' Render dynamic prediction and contrast sections
#'
#' @param recipe A `wmfmAnalysisRecipe` object.
#'
#' @return Character vector containing Quarto source lines.
#'
#' @keywords internal
#' @noRd
renderAnalysisRecipeDynamicQuarto = function(recipe) {
  validateAnalysisRecipe(recipe)
  lines = character(0)

  predictions = recipe$sections$predictions %||% list()
  if (length(predictions) > 0) {
    lines = c(lines, "", "# Predictions", "")
    for (index in seq_along(predictions)) {
      lines = c(lines, renderAnalysisRecipePredictionChunk(recipe, predictions[[index]], index), "")
    }
  }

  contrasts = recipe$sections$contrasts %||% list()
  if (length(contrasts) > 0) {
    lines = c(lines, "", "# Contrasts", "")
    for (index in seq_along(contrasts)) {
      lines = c(lines, renderAnalysisRecipeContrastChunk(contrasts[[index]], index), "")
    }
  }

  lines
}

#' Render one prediction chunk
#'
#' @keywords internal
#' @noRd
renderAnalysisRecipePredictionChunk = function(recipe, prediction, index) {
  level = formatAnalysisRecipeNumber(prediction$level %||% 0.95)
  modelType = recipe$model$modelType %||% ""
  target = prediction$target %||% "mean_response"

  questionLines = character(0)
  question = sanitiseAnalysisRecipeComment(prediction$question %||% "")
  if (nzchar(question)) {
    questionLines = paste0("# Question: ", question)
  }

  newDataLines = renderAnalysisRecipeDataFrameLines("predictionData", prediction$newData)

  predictionLines = if (identical(modelType, "lm")) {
    renderAnalysisRecipeLmPredictionLines(prediction, target, level)
  } else {
    renderAnalysisRecipeGlmPredictionLines(prediction, level)
  }

  renderAnalysisRecipeCodeChunk(
    paste0("prediction-", index),
    c(questionLines, newDataLines, "", predictionLines)
  )
}

#' Render the prediction code for a linear model
#'
#' @keywords internal
#' @noRd
renderAnalysisRecipeLmPredictionLines = function(prediction, target, level) {
  intervalNames = "meanInterval"
  lines = c(
    "# Confidence interval for the mean response",
    "meanInterval = predict(",
    "  modelFit,",
    "  newdata = predictionData,",
    "  interval = \"confidence\",",
    paste0("  level = ", level),
    ")",
    "meanInterval"
  )

  if (identical(target, "individual_outcome")) {
    intervalNames = c(intervalNames, "predictionInterval")
    lines = c(
      lines,
      "",
      "# Prediction interval for one new observation",
      "predictionInterval = predict(",
      "  modelFit,",
      "  newdata = predictionData,",
      "  interval = \"prediction\",",
      paste0("  level = ", level),
      ")",
      "predictionInterval"
    )
  }

  transformation = prediction$responseTransformation
  if (is.list(transformation)) {
    inverseLines = vapply(
      intervalNames,
      function(name) {
        analysisRecipeInverseExpression(
          inverseType = transformation$inverseType,
          parameters = transformation$parameters %||% list(),
          valueText = name
        ) %||% NA_character_
      },
      character(1)
    )
    if (!anyNA(inverseLines)) {
      lines = c(
        lines,
        "",
        paste0(
          "# The model is for ",
          sanitiseAnalysisRecipeComment(transformation$transformedResponse %||% "the transformed response"),
          ". Back-transform to the original scale of ",
          sanitiseAnalysisRecipeComment(transformation$originalResponse %||% "the response"),
          ":"
        ),
        unname(inverseLines)
      )
    }
  }

  lines
}

#' Render the prediction code for a generalised linear model
#'
#' The interval is built on the link scale and transformed, as the app does.
#'
#' @keywords internal
#' @noRd
renderAnalysisRecipeGlmPredictionLines = function(prediction, level) {
  isOdds = identical(prediction$scale %||% "response", "odds")
  upperProbability = formatAnalysisRecipeNumber((1 + as.numeric(level)) / 2)

  lines = c(
    "linkPrediction = predict(",
    "  modelFit,",
    "  newdata = predictionData,",
    "  type = \"link\",",
    "  se.fit = TRUE",
    ")",
    paste0("criticalValue = qnorm(", upperProbability, ")"),
    if (isOdds) {
      "toReportedScale = exp  # the odds scale"
    } else {
      "toReportedScale = family(modelFit)$linkinv"
    },
    "",
    "predictionResult = data.frame(",
    "  fit = toReportedScale(linkPrediction$fit),",
    "  lower = toReportedScale(linkPrediction$fit - criticalValue * linkPrediction$se.fit),",
    "  upper = toReportedScale(linkPrediction$fit + criticalValue * linkPrediction$se.fit)",
    ")",
    "predictionResult"
  )

  if (isTRUE(prediction$futureIntervalOmitted)) {
    lines = c(
      lines,
      "# The app also gave an interval for a single future outcome; it is not reproduced here."
    )
  }

  lines
}

#' Write R code that applies a response back-transformation
#'
#' @param inverseType Inverse type, as used by `backTransformResponseValues()`.
#' @param parameters Transformation parameters (for example `constant`).
#' @param valueText R expression the inverse is applied to.
#'
#' @return Character scalar, or `NULL` when the inverse is not supported.
#'
#' @keywords internal
#' @noRd
analysisRecipeInverseExpression = function(inverseType, parameters = list(), valueText) {
  constant = suppressWarnings(as.numeric(parameters$constant %||% NA_real_))
  constantText = if (is.finite(constant)) formatAnalysisRecipeNumber(constant) else NA_character_

  switch(
    inverseType %||% "",
    exp = paste0("exp(", valueText, ")"),
    power10 = paste0("10^", valueText),
    expm1 = paste0("expm1(", valueText, ")"),
    square = paste0(valueText, "^2"),
    addConstant = if (!is.na(constantText)) paste0(valueText, " + ", constantText),
    subtractConstant = if (!is.na(constantText)) paste0(valueText, " - ", constantText),
    subtractFromConstant = if (!is.na(constantText)) paste0(constantText, " - ", valueText),
    multiplyConstant = if (!is.na(constantText)) paste0(valueText, " * ", constantText),
    divideConstant = if (!is.na(constantText)) paste0(valueText, " / ", constantText),
    rootConstant = if (!is.na(constantText)) paste0(valueText, "^(1 / ", constantText, ")"),
    NULL
  )
}

#' Render one contrast chunk
#'
#' @keywords internal
#' @noRd
renderAnalysisRecipeContrastChunk = function(contrast, index) {
  renderAnalysisRecipeCodeChunk(
    paste0("contrast-", index),
    contrast$codeLines
  )
}

#' Render named values as a data frame assignment
#'
#' Factor columns are written with their full level set, so `model.matrix()`
#' codes them as the model did. Names that are not syntactic R names are
#' backquoted.
#'
#' @param objectName Name of the data frame to assign.
#' @param values Named list or data frame.
#'
#' @return Character vector of R source lines.
#'
#' @keywords internal
#' @noRd
renderAnalysisRecipeDataFrameLines = function(objectName, values) {
  values = as.list(values)
  columnNames = names(values)
  quotedNames = ifelse(
    make.names(columnNames) == columnNames,
    columnNames,
    paste0("`", gsub("`", "\\`", columnNames, fixed = TRUE), "`")
  )

  valueLines = vapply(
    seq_along(values),
    function(index) {
      suffix = if (index < length(values)) "," else ""
      paste0("  ", quotedNames[index], " = ", deparseAnalysisRecipeValue(values[[index]]), suffix)
    },
    character(1)
  )

  checkNames = if (all(quotedNames == columnNames)) character(0) else "  check.names = FALSE"
  if (length(checkNames) > 0 && length(valueLines) > 0) {
    valueLines[length(valueLines)] = paste0(valueLines[length(valueLines)], ",")
  }

  c(paste0(objectName, " = data.frame("), valueLines, checkNames, ")")
}

#' Write one value as R source on a single line
#'
#' @keywords internal
#' @noRd
deparseAnalysisRecipeValue = function(value) {
  if (is.factor(value)) {
    return(paste0(
      "factor(",
      deparseAnalysisRecipeValue(as.character(value)),
      ", levels = ",
      deparseAnalysisRecipeValue(levels(value)),
      ")"
    ))
  }
  if (is.numeric(value)) {
    formatted = vapply(value, formatAnalysisRecipeNumber, character(1))
    if (length(formatted) == 1) {
      return(formatted)
    }
    return(paste0("c(", paste(formatted, collapse = ", "), ")"))
  }
  paste(deparse(value, width.cutoff = 500L), collapse = " ")
}

#' Format a number for generated code without losing precision
#'
#' @keywords internal
#' @noRd
formatAnalysisRecipeNumber = function(value) {
  value = as.numeric(value)
  if (is.na(value)) {
    return("NA")
  }
  format(value, digits = 15, scientific = FALSE, trim = TRUE)
}

#' Make text safe for a one-line R comment
#'
#' @keywords internal
#' @noRd
sanitiseAnalysisRecipeComment = function(text) {
  text = paste(as.character(text %||% ""), collapse = " ")
  trimws(gsub("[[:space:]]+", " ", text))
}
