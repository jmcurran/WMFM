#' Fit a WMFM model: the one fitting path for the app and `runModel()`
#'
#' Prepares the data and fits a linear, logistic or Poisson model. The app and
#' [runModel()] both call this, so the evaluation tools (which go through
#' `runModel()`) fit exactly the model a student sees.
#'
#' Preparation rules:
#' * Variables in `factorVariables`, and any character or ordered-factor
#'   predictor, become nominal factors with `coerceWmfmFactor()`. This keeps
#'   their level order (the first level is the baseline) and uses treatment
#'   contrasts rather than the polynomial contrasts R gives ordered factors.
#' * For `"lm"`, a 2-level factor response is recoded 0/1 (second level = 1).
#' * For `"logistic"`, a 2-value character response becomes a factor.
#'
#' A model with coefficients R cannot estimate (aliased terms, shown as `NA`)
#' is rejected with an explanation, because everything downstream needs every
#' coefficient.
#'
#' The function never signals a fitting error or warning: errors are returned
#' in `error` and warnings in `warnings`, so a caller in a Shiny observer
#' cannot end the session.
#'
#' @param data A data frame.
#' @param formula A two-sided model formula. Validate user-typed text with
#'   [parseWmfmFormulaText()] first.
#' @param modelType One of `"lm"`, `"logistic"` or `"poisson"`.
#' @param factorVariables Character vector of variables to treat as factors
#'   (the app's Factors bucket).
#' @param maxPredictors Maximum number of distinct predictor variables.
#'
#' @return A list with `ok`, `model` (or `NULL`), `error` (character scalar
#'   or `NULL`), `warnings` (fit warnings), `notes` (things the user should be
#'   told, such as response recoding), `data` (the prepared data),
#'   `responseName`, `predictorNames`, `factorVariables` and
#'   `orderedFactorVariables` (variables that were ordered factors before
#'   coercion).
#'
#' @keywords internal
fitWmfmModel = function(
    data,
    formula,
    modelType,
    factorVariables = character(0),
    maxPredictors = 4L
) {
  result = list(
    ok = FALSE,
    model = NULL,
    error = NULL,
    warnings = character(0),
    notes = character(0),
    data = NULL,
    responseName = NA_character_,
    predictorNames = character(0),
    factorVariables = character(0),
    orderedFactorVariables = character(0)
  )
  fail = function(message) {
    result$error = message
    result
  }

  if (!is.data.frame(data)) {
    return(fail("`data` must be a data frame."))
  }
  if (!inherits(formula, "formula") || length(formula) != 3L) {
    return(fail("The formula needs a response and predictors, e.g. y ~ x1 + x2"))
  }
  if (!is.character(modelType) || length(modelType) != 1L ||
      !modelType %in% c("lm", "logistic", "poisson")) {
    return(fail(buildUnknownModelTypeMessage()))
  }

  allVars = all.vars(formula)
  missingVars = setdiff(allVars, names(data))
  if (length(missingVars) > 0) {
    return(fail(paste("Unknown variable(s):", paste(missingVars, collapse = ", "))))
  }

  responseName = allVars[1]
  predictorNames = unique(setdiff(allVars, responseName))
  result$responseName = responseName
  result$predictorNames = predictorNames

  if (length(predictorNames) > maxPredictors) {
    return(fail(buildTooManyPredictorsMessage(predictorNames)))
  }

  responseCheck = validateResponseVar(data, responseName, modelType)
  if (!isTRUE(responseCheck$ok)) {
    return(fail(responseCheck$reason))
  }

  dataModel = data

  needsCoercion = vapply(
    predictorNames,
    function(variableName) {
      is.character(data[[variableName]]) || is.ordered(data[[variableName]])
    },
    logical(1)
  )
  factorVariables = intersect(
    union(as.character(factorVariables %||% character(0)), predictorNames[needsCoercion]),
    names(data)
  )
  orderedFactorVariables = factorVariables[vapply(
    factorVariables,
    function(variableName) is.ordered(data[[variableName]]),
    logical(1)
  )]
  for (variableName in factorVariables) {
    dataModel[[variableName]] = coerceWmfmFactor(dataModel[[variableName]])
  }
  result$factorVariables = factorVariables
  result$orderedFactorVariables = orderedFactorVariables

  response = dataModel[[responseName]]

  if (identical(modelType, "lm") && is.factor(response) && nlevels(response) == 2) {
    responseLevels = levels(response)
    dataModel[[responseName]] = as.numeric(response == responseLevels[2])
    result$notes = c(
      result$notes,
      buildLinearModelBinaryFactorRecodingMessage(responseName, responseLevels)
    )
  }

  if (identical(modelType, "logistic") && is.character(response)) {
    dataModel[[responseName]] = factor(response)
  }

  result$data = dataModel

  # Fit in an environment holding the prepared data as `data`, attached to
  # the formula. The model call then reads `lm(formula = y ~ x, data = data)`
  # and `eval(model$call$data, environment(formula(model)))` returns the
  # prepared data, which later code relies on.
  fitEnv = new.env(parent = environment(formula) %||% baseenv())
  fitEnv$data = dataModel
  fitEnv$lm = stats::lm
  fitEnv$glm = stats::glm
  fitEnv$binomial = stats::binomial
  fitEnv$poisson = stats::poisson
  environment(formula) = fitEnv

  fitCall = switch(
    modelType,
    lm = bquote(lm(.(formula), data = data)),
    logistic = bquote(glm(.(formula), family = binomial(link = "logit"), data = data)),
    poisson = bquote(glm(.(formula), family = poisson(link = "log"), data = data))
  )

  fit = runWmfmModelFit(function() eval(fitCall, fitEnv))
  result$warnings = fit$warnings

  if (!isTRUE(fit$ok)) {
    result$error = buildModelFitErrorMessage(fit$error)
    return(result)
  }

  # A coefficient R could not estimate (NA) means the model is aliased. The
  # equations, intervals, audit and explanation all assume every coefficient
  # exists, so stop here with an explanation rather than fail later.
  aliasedTerms = names(stats::coef(fit$model))[is.na(stats::coef(fit$model))]
  if (length(aliasedTerms) > 0) {
    result$error = buildAliasedCoefficientsMessage(aliasedTerms)
    return(result)
  }

  result$ok = TRUE
  result$model = fit$model
  result
}

#' Build message for a model with coefficients that cannot be estimated
#'
#' @param aliasedTerms Character vector of coefficient names that are `NA`.
#'
#' @return A character scalar notification message.
#'
#' @keywords internal
buildAliasedCoefficientsMessage = function(aliasedTerms) {
  paste0(
    "The model can't be fitted as written, because these coefficients can't be estimated: ",
    paste(aliasedTerms, collapse = ", "), ". ",
    "They are completely determined by other terms in the model. This happens when ",
    "two variables always change together, or when an interaction includes a ",
    "combination of factor levels with no observations. ",
    "Remove one of the variables involved, or drop the interaction, and fit again."
  )
}
