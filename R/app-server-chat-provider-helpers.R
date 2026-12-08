#' Build the current chat provider status message
#'
#' @param backend Active chat backend.
#' @param ollamaModel Active Ollama model name.
#' @param ollamaThinkLow Whether Ollama low-thinking mode is active.
#'
#' @return A character string for the chat provider status display.
#' @keywords internal
buildChatProviderStatus = function(backend, ollamaModel, ollamaThinkLow) {
  backend = tolower(trimws(backend %||% "ollama"))

  if (identical(backend, "claude")) {
    return("Current provider: Claude")
  }

  paste0(
    "Current provider: Ollama (model: ",
    ollamaModel %||% wmfmProviderDefaults()$ollamaModel,
    if (isTRUE(ollamaThinkLow)) ", low thinking" else ", normal thinking",
    ")"
  )
}

#' Build the unknown chat provider message
#'
#' @return A character string for an error notification.
#' @keywords internal
buildUnknownChatProviderMessage = function() {
  "Unknown provider selected."
}
