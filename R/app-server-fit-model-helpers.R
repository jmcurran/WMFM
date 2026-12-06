#' Build message for a failed chat provider connection.
#'
#' @param details Character scalar error details.
#'
#' @return A character scalar notification message.
#'
#' @keywords internal
buildChatProviderConnectionFailedMessage = function(details) {
  paste(
    "Could not connect to the language model server.",
    "The model will still be fitted, but equations/explanation\n",
    "from the language model will be unavailable.\n\nDetails: ",
    details
  )
}

#' Build message for missing language model fallback.
#'
#' @return A character scalar notification message.
#'
#' @keywords internal
buildNoLanguageModelAvailableMessage = function() {
  paste(
    "No language model is available at the moment.",
    "The model will still be fitted and deterministic equations will be shown,",
    "but no narrative explanation can be generated."
  )
}

#' Build message for too many predictors in the fitted model formula.
#'
#' @param predictorNames Character vector of predictor names.
#'
#' @return A character scalar notification message.
#'
#' @keywords internal
buildTooManyPredictorsMessage = function(predictorNames) {
  paste0(
    "This app only allows models with at most 4 covariates. ",
    "Your formula currently uses ", length(predictorNames), " predictors: ",
    paste(predictorNames, collapse = ", "), "."
  )
}

#' Build message for recoding a binary factor response for linear regression.
#'
#' @param responseName Character scalar response variable name.
#' @param levels Character vector containing the two factor levels.
#'
#' @return A character scalar notification message.
#'
#' @keywords internal
buildLinearModelBinaryFactorRecodingMessage = function(responseName, levels) {
  paste0(
    "The response variable '", responseName, "' is a 2-level factor.\n",
    "For linear regression, it has been recoded to numeric.\n",
    "Coding used:  ", levels[1], " -> 0,   ", levels[2], " -> 1"
  )
}

#' Build message for non-binary character logistic responses.
#'
#' @param responseName Character scalar response variable name.
#' @param nValues Integer number of distinct values.
#'
#' @return A character scalar notification message.
#'
#' @keywords internal
buildLogisticCharacterResponseMessage = function(responseName, nValues) {
  paste0(
    "Logistic regression requires a binary response. ",
    responseName, " is a character vector with ", nValues, " distinct values."
  )
}

#' Build message for non-binary factor logistic responses.
#'
#' @param responseName Character scalar response variable name.
#' @param nLevels Integer number of factor levels.
#'
#' @return A character scalar notification message.
#'
#' @keywords internal
buildLogisticFactorResponseMessage = function(responseName, nLevels) {
  paste0(
    "Logistic regression requires a factor with 2 levels. ",
    responseName, " has ", nLevels, " levels."
  )
}

#' Build message for numeric logistic responses with values other than 0/1.
#'
#' @param responseName Character scalar response variable name.
#' @param values Numeric vector of observed response values.
#'
#' @return A character scalar notification message.
#'
#' @keywords internal
buildLogisticNumericResponseMessage = function(responseName, values) {
  paste0(
    "Numeric logistic responses must be 0/1. ",
    responseName, " has values: ",
    paste(head(sort(values), 5), collapse = ", "), " ..."
  )
}

#' Build message for unsupported logistic response types.
#'
#' @return A character scalar notification message.
#'
#' @keywords internal
buildLogisticUnsupportedResponseMessage = function() {
  "Logistic regression requires either a binary factor, numeric 0/1, or a 2-level character vector."
}

#' Build message for Poisson response warnings.
#'
#' @return A character scalar notification message.
#'
#' @keywords internal
buildPoissonResponseWarningMessage = function() {
  "Warning: response has negative or non-integer values. Poisson regression expects non-negative counts."
}

#' Build message for unknown model type errors.
#'
#' @return A character scalar notification message.
#'
#' @keywords internal
buildUnknownModelTypeMessage = function() {
  "Unknown model type."
}

#' Fit a model, catching errors and collecting warnings
#'
#' Runs `fitFunction()` so that a fitting error cannot end the Shiny session
#' (an uncaught error in an observer disconnects it) and so that warnings
#' such as perfect separation reach the student instead of the console.
#'
#' @param fitFunction A function of no arguments that fits and returns the
#'   model, e.g. `function() lm(f, data = dfMod)`.
#'
#' @return A list with `ok` (logical), `model` (the fitted model or `NULL`),
#'   `error` (character scalar or `NULL`) and `warnings` (character vector).
#'
#' @keywords internal
runWmfmModelFit = function(fitFunction) {
  state = new.env(parent = emptyenv())
  state$warnings = character(0)

  model = tryCatch(
    withCallingHandlers(
      fitFunction(),
      warning = function(w) {
        state$warnings = c(state$warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) e
  )

  if (inherits(model, "error")) {
    return(list(
      ok = FALSE,
      model = NULL,
      error = conditionMessage(model),
      warnings = unique(state$warnings)
    ))
  }

  list(ok = TRUE, model = model, error = NULL, warnings = unique(state$warnings))
}

#' Build message for a model that could not be fitted
#'
#' @param errorMessage Character scalar error message from the fitting call.
#'
#' @return A character scalar notification message.
#'
#' @keywords internal
buildModelFitErrorMessage = function(errorMessage) {
  errorMessage = trimws(as.character(errorMessage %||% ""))[1]

  explanation =
    if (grepl("contrasts can be applied only to factors with 2 or more levels", errorMessage, fixed = TRUE)) {
      paste(
        "A factor in the model has only one level (after rows with missing",
        "values are removed), so its effect can't be estimated."
      )
    } else if (grepl("0 (non-NA) cases", errorMessage, fixed = TRUE)) {
      "No rows are left after removing rows with missing values in the model variables."
    } else if (grepl("NA/NaN/Inf", errorMessage, fixed = TRUE)) {
      paste(
        "A variable in the model contains infinite or undefined values,",
        "for example from taking the log of zero or a negative number."
      )
    } else {
      NULL
    }

  paste0(
    "The model could not be fitted. ",
    if (!is.null(explanation)) paste0(explanation, " ") else "",
    "\n\nDetails: ", errorMessage
  )
}

#' Build message for warnings raised while fitting a model
#'
#' @param warnings Character vector of warning messages from the fitting call.
#'
#' @return A character scalar notification message, or `NULL` when there are
#'   no warnings.
#'
#' @keywords internal
buildModelFitWarningMessage = function(warnings) {
  warnings = unique(trimws(as.character(warnings)))
  warnings = warnings[nzchar(warnings)]
  if (length(warnings) == 0) {
    return(NULL)
  }

  explain = function(w) {
    if (grepl("fitted probabilities numerically 0 or 1", w, fixed = TRUE)) {
      paste(
        "Some fitted probabilities are essentially 0 or 1. This usually means",
        "a predictor (or combination of predictors) separates the two outcomes",
        "almost perfectly, so the estimates and their standard errors are not reliable."
      )
    } else if (grepl("algorithm did not converge", w, fixed = TRUE)) {
      "The fitting algorithm did not converge, so the estimates may not be reliable."
    } else if (grepl("non-integer", w, fixed = TRUE)) {
      "The response has non-integer values, but a Poisson model expects whole-number counts."
    } else if (grepl("essentially perfect fit", w, fixed = TRUE)) {
      "The model fits the data essentially perfectly, so the summary statistics may not be reliable."
    } else {
      w
    }
  }

  explained = unique(vapply(warnings, explain, character(1), USE.NAMES = FALSE))

  paste0(
    "The model was fitted, but with a warning:\n\n",
    paste0("- ", explained, collapse = "\n")
  )
}
