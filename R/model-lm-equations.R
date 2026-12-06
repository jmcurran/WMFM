#' Get fitted-model equations using either the deterministic engine or the language model
#'
#' Uses the legacy language-model path by default for backward compatibility.
#' Higher-level entry points such as `getModelEquations()` and `runModel()` now
#' explicitly request deterministic equations by default.
#'
#' @param model A fitted model object, typically of class \code{"lm"} or
#'   \code{"glm"}.
#' @param chat Optional chat provider object as returned by
#'   \code{getChatProvider()}. Required when \code{method = "llm"}.
#' @param method Character string giving the equation engine. Must be one of
#'   \code{"llm"} or \code{"deterministic"}.
#' @param digits Integer number of decimal places for displayed coefficients in
#'   the deterministic path. Defaults to \code{2}.
#'
#' @return Either a deterministic equation table or the existing language-model
#'   equation object.
#' @keywords internal
#'
#' @importFrom stats formula model.frame
lmEquations = function(
    model,
    chat = NULL,
    method = c("llm", "deterministic"),
    digits = 2
) {

  method = match.arg(method)

  if (identical(method, "deterministic")) {
    return(buildDeterministicEquationTable(model = model, digits = digits))
  }

  warning(
    "LLM-based equation generation is deprecated; deterministic equations are now the default.",
    call. = FALSE
  )

  if (is.null(chat)) {
    stop("`chat` must be supplied when `method = \"llm\"`.", call. = FALSE)
  }

  # The response depends only on the prompt and the provider/model.
  prompt = lmToPrompt(model)
  key = buildWmfmLlmCacheKey("equations", prompt, chat)

  cached = getWmfmLlmCacheValue(key)
  if (!is.null(cached)) {
    return(cached)
  }

  output = chat$chat(prompt)

  setWmfmLlmCacheValue(key, output)
  output
}
