buildAppEquations = function(
    model,
    chatProvider = NULL,
    equationMethod = c("deterministic", "llm")
) {

  equationMethod = match.arg(equationMethod)

  if (identical(equationMethod, "deterministic")) {
    return(list(
      equations = getModelEquations(
        model = model,
        method = "deterministic"
      ),
      equationMethodUsed = "deterministic",
      equationFallbackUsed = FALSE
    ))
  }

  if (is.null(chatProvider)) {
    return(list(
      equations = getModelEquations(
        model = model,
        method = "deterministic"
      ),
      equationMethodUsed = "deterministic",
      equationFallbackUsed = TRUE
    ))
  }

  llmEquations = tryCatch(
    getModelEquations(
      model = model,
      method = "llm",
      chat = chatProvider
    ),
    error = function(e) {
      NULL
    }
  )

  if (!is.null(llmEquations)) {
    return(list(
      equations = llmEquations,
      equationMethodUsed = "llm",
      equationFallbackUsed = FALSE
    ))
  }

  list(
    equations = getModelEquations(
      model = model,
      method = "deterministic"
    ),
    equationMethodUsed = "deterministic",
    equationFallbackUsed = TRUE
  )
}

#' Build app-side explanation text for a fitted model
#'
#' @param model A fitted model object, typically of class `lm` or `glm`.
#' @param chatProvider Optional chat provider object. Defaults to `NULL`.
#' @param useExplanationCache Logical. Passed through to `lmExplanation()` when
#'   chat is available. Defaults to `TRUE`.
#'
#' @return A character string containing the generated explanation, or `NULL`
#'   when there is no usable chat provider. An error from the provider (for
#'   example, a server that cannot be reached) is not caught here, so the
#'   caller can report it.
#' @keywords internal
buildAppExplanation = function(model, chatProvider = NULL, useExplanationCache = TRUE) {

  if (is.null(chatProvider)) {
    return(NULL)
  }

  if (isWmfmDummyChatProvider(chatProvider)) {
    return(NULL)
  }

  # Errors (for example, a provider that cannot be reached) are passed to the
  # caller, which tells the user why there is no explanation.
  lmExplanation(
    model = model,
    chat = chatProvider,
    useCache = useExplanationCache
  )
}

#' Build app-side explanation audit output for a fitted model
#'
#' Creates the deterministic audit trail used by the transparency panel in the
#' app. This does not depend on an active chat provider.
#'
#' The returned object is expected to match the same contract used by
#' `buildModelExplanationAudit()` so that later UI and teaching-summary helpers
#' can rely on one stable audit structure.
#'
#' @param model A fitted model object, typically of class `lm` or `glm`.
#'
#' @return A `wmfmExplanationAudit` object or `NULL` if audit construction
#'   fails.
#' @keywords internal
buildAppExplanationAudit = function(model) {

  tryCatch(
    {
      audit = buildModelExplanationAudit(model = model)
      validateWmfmExplanationAudit(x = audit)
      audit
    },
    error = function(e) {
      NULL
    }
  )
}
