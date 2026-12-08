#' Get a plain-language explanation via the language model
#'
#' Calls the chat provider with a prompt constructed from a fitted model and
#' returns a narrative explanation of the model.
#'
#' By default, results are cached based on the model formula and coefficients
#' so that repeated requests for the same fitted model do not repeatedly query
#' the language model. This behaviour can be disabled by setting
#' `useCache = FALSE`, which is useful when deliberately testing variation
#' across repeated language model calls.
#'
#' @param model A fitted model object, typically of class \code{"lm"} or
#'   \code{"glm"}.
#' @param chat A chat provider object as returned by \code{getChatProvider()}.
#' @param useCache Logical. Should explanation results be cached and reused for
#'   identical fitted models? Defaults to `TRUE`.
#' @param diagnostics Optional environment populated with prompt and explanation
#'   text at each generation boundary. Intended for evaluation diagnostics.
#'
#' @return A character scalar containing the explanation text returned by the
#'   language model.
#' @keywords internal
#' @importFrom stats formula model.frame
lmExplanation = function(model, chat, useCache = TRUE, diagnostics = NULL) {

  if (!is.logical(useCache) || length(useCache) != 1 || is.na(useCache)) {
    stop("`useCache` must be TRUE or FALSE.", call. = FALSE)
  }

  if (!is.null(diagnostics) && !is.environment(diagnostics)) {
    stop("`diagnostics` must be an environment or NULL.", call. = FALSE)
  }

  recordDiagnostic = function(name, value) {
    if (!is.null(diagnostics)) {
      diagnostics[[name]] = value
    }
  }

  recordDiagnostic("cacheHit", FALSE)
  recordDiagnostic("llmCalled", FALSE)
  recordDiagnostic("promptText", NULL)
  recordDiagnostic("rawLlmText", NULL)
  recordDiagnostic("normalisedLlmText", NULL)
  recordDiagnostic("assembledExplanationText", NULL)

  followupPayload = attr(model, "wmfm_model_followup_payload", exact = TRUE)
  followupRoute = if (is.list(followupPayload)) {
    followupPayload$questionRoute %||% NULL
  } else {
    NULL
  }
  if (inherits(followupRoute, "wmfmQuestionRoute") &&
      !followupRoute$route %in% c("model_answer", "explanation_preference") &&
      nzchar(trimws(as.character(followupRoute$deterministicResponse %||% "")))) {
    output = trimws(as.character(followupRoute$deterministicResponse))
    recordDiagnostic("assembledExplanationText", output)
    return(output)
  }

  researchRoute = attr(model, "wmfm_research_question_route", exact = TRUE)
  researchObjective = attr(model, "wmfm_research_question_objective", exact = TRUE)
  # A causal question gets the full explanation of the fitted association,
  # followed by a note on what a causal conclusion would need.
  objectiveAllowsModelAnswer = isCausalResearchQuestion(model) ||
    (inherits(researchObjective, "wmfmQuestionObjective") &&
      researchObjective$route %in% researchQuestionRoutesWithFullExplanation())
  if (inherits(researchRoute, "wmfmQuestionRoute") &&
      !researchRoute$route %in% researchQuestionRoutesWithFullExplanation() &&
      !isTRUE(objectiveAllowsModelAnswer)) {
    output = if (inherits(researchObjective, "wmfmQuestionObjective")) {
      buildDeterministicResearchQuestionClarification(
        objective = researchObjective,
        model = model
      )
    } else {
      trimws(as.character(researchRoute$deterministicResponse %||% ""))
    }
    output = appendDeterministicFollowupAnswer(explanation = output, model = model)
    recordDiagnostic("assembledExplanationText", output)
    return(output)
  }

  # Build the prompt first: the LLM response depends only on the prompt and
  # the provider/model, so those form the cache key. Only the LLM's own text is
  # cached; the deterministic answers are added afresh on every call.
  prompt = lmToExplanationPrompt(model)
  recordDiagnostic("promptText", prompt)
  key = buildWmfmLlmCacheKey("explanation", prompt, chat)

  output = if (isTRUE(useCache)) getWmfmLlmCacheValue(key) else NULL

  if (!is.null(output)) {
    recordDiagnostic("cacheHit", TRUE)
  } else {
    recordDiagnostic("llmCalled", TRUE)
    rawOutput = chat$chat(prompt)
    recordDiagnostic("rawLlmText", rawOutput)

    output = normaliseNumericExpressions(rawOutput)

    if (isTRUE(useCache)) {
      setWmfmLlmCacheValue(key, output)
    }
  }
  recordDiagnostic("normalisedLlmText", output)

  output = removeIntervalOverlapReasoning(output)
  output = addDeterministicResearchQuestionAnswer(explanation = output, model = model)
  output = joinExplanationParagraphs(output, buildPoissonOverdispersionNote(model))
  output = appendDeterministicFollowupAnswer(explanation = output, model = model)
  recordDiagnostic("assembledExplanationText", output)

  output
}

