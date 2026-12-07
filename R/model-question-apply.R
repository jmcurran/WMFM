#' Attach a research question and its routing to a fitted model
#'
#' Stores the research question, its route and its objective as model
#' attributes, which the explanation prompt and the explanation assembly read.
#'
#' @param model A fitted `lm` or `glm`.
#' @param researchQuestion Character scalar research question.
#'
#' @return The model with the research-question attributes set. An empty
#'   question removes them.
#'
#' @keywords internal
#' @noRd
attachResearchQuestionToModel = function(model, researchQuestion) {
  researchQuestion = trimws(as.character(researchQuestion %||% ""))
  if (!length(researchQuestion) || !nzchar(researchQuestion[[1]])) {
    attr(model, "wmfm_research_question") = NULL
    attr(model, "wmfm_research_question_raw") = NULL
    attr(model, "wmfm_research_question_route") = NULL
    attr(model, "wmfm_research_question_objective") = NULL
    return(model)
  }
  researchQuestion = researchQuestion[[1]]

  attr(model, "wmfm_research_question") = gsub("\"", "\\\"", researchQuestion, fixed = TRUE)
  attr(model, "wmfm_research_question_raw") = researchQuestion
  attr(model, "wmfm_research_question_route") = buildResearchQuestionRoute(
    model = model,
    researchQuestion = researchQuestion
  )
  attr(model, "wmfm_research_question_objective") = buildResearchQuestionObjective(
    model = model,
    researchQuestion = researchQuestion
  )
  model
}

#' Route and answer a follow-up question deterministically
#'
#' Classifies the follow-up question, adds the deterministic answers WMFM can
#' compute (prediction, residuals, comparable observations, unit change,
#' adjustment comparison) and attaches the question route.
#'
#' @param model A fitted `lm` or `glm`.
#' @param followupQuestion Character scalar follow-up question; may be empty.
#'
#' @return The follow-up payload list.
#'
#' @keywords internal
#' @noRd
buildModelFollowupPayload = function(model, followupQuestion) {
  followupQuestion = trimws(as.character(followupQuestion %||% ""))
  payload = classifyAndRouteModelFollowupQuestion(
    followupQuestion = followupQuestion,
    model = model
  )
  payload = enrichFollowupPayloadWithLmPrediction(model = model, followupPayload = payload)
  payload = enrichFollowupPayloadWithObservationResiduals(model = model, followupPayload = payload)
  payload = enrichFollowupPayloadWithComparableObservations(model = model, followupPayload = payload)
  payload = enrichFollowupPayloadWithUnitChange(model = model, followupPayload = payload)
  payload = enrichFollowupPayloadWithAdjustmentComparison(model = model, followupPayload = payload)
  attachQuestionRouteToModelFollowupPayload(
    followupQuestion = followupQuestion,
    followupPayload = payload,
    model = model
  )
}

#' Attach a follow-up question and its deterministic answer to a fitted model
#'
#' @inheritParams buildModelFollowupPayload
#'
#' @return The model with the follow-up attributes set.
#'
#' @keywords internal
#' @noRd
attachFollowupQuestionToModel = function(model, followupQuestion) {
  payload = buildModelFollowupPayload(model, followupQuestion)
  attr(model, "wmfm_model_followup_question") = payload$originalText
  attr(model, "wmfm_model_followup_payload") = payload
  model
}

#' Apply the app's research and follow-up questions to a fitted model
#'
#' Used when the model is fitted and again whenever either question changes
#' afterwards, so the explanation always answers the questions on screen.
#'
#' @param model A fitted `lm` or `glm`.
#' @param researchQuestion Character scalar research question.
#' @param followupQuestion Character scalar follow-up question; may be empty.
#'
#' @return A list with `model` (with the question attributes set) and
#'   `promptDiagnostics` (for the developer diagnostics panel).
#'
#' @keywords internal
#' @noRd
applyModelQuestions = function(model, researchQuestion, followupQuestion) {
  model = attachResearchQuestionToModel(model, researchQuestion)
  model = attachFollowupQuestionToModel(model, followupQuestion)

  followupPayload = attr(model, "wmfm_model_followup_payload", exact = TRUE)
  promptPreview = lmToExplanationPrompt(model)

  list(
    model = model,
    promptDiagnostics = list(
      researchQuestionObjective = attr(model, "wmfm_research_question_objective", exact = TRUE),
      followupText = followupPayload$originalText %||% "",
      followupPayload = followupPayload,
      assembledPrompt = promptPreview,
      hasFollowupInPrompt = grepl("Follow-up model question", promptPreview, fixed = TRUE),
      hasPredictionPayloadInPrompt = grepl("WMFM deterministic prediction payload", promptPreview, fixed = TRUE),
      hasSeparateFollowupParagraphInstruction = grepl(
        "separate paragraph after the main research-question answer",
        promptPreview,
        fixed = TRUE
      )
    )
  )
}

#' Check whether a model's questions differ from the ones on screen
#'
#' @param model A fitted model with question attributes, or `NULL`.
#' @param researchQuestion Character scalar research question on screen.
#' @param followupQuestion Character scalar follow-up question on screen.
#'
#' @return Logical scalar; `FALSE` when there is no model.
#'
#' @keywords internal
#' @noRd
modelQuestionsChanged = function(model, researchQuestion, followupQuestion) {
  if (is.null(model)) {
    return(FALSE)
  }
  fittedResearch = attr(model, "wmfm_research_question_raw", exact = TRUE) %||% ""
  fittedFollowup = attr(model, "wmfm_model_followup_question", exact = TRUE) %||% ""

  !identical(trimws(as.character(researchQuestion %||% "")), trimws(fittedResearch)) ||
    !identical(trimws(as.character(followupQuestion %||% "")), trimws(fittedFollowup))
}
