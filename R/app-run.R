#' Run the Model Builder app
#'
#' Launches the WMFM Shiny application. The Ollama base URL used for
#' language-model calls can be configured here.
#'
#' @param ollamaBaseUrl Optional character string giving the base URL of
#'   the Ollama server, for example \code{"http://localhost:11434"}.
#'   If \code{NULL}, the function uses the current value of the option
#'   \code{"wmfm.ollama_base_url"} if set, otherwise a built-in default.
#'
#' @return A \code{shiny.appobj}, invisibly.
#'
#' @export
runWMFMApp = function(ollamaBaseUrl = NULL) {
  shiny::shinyApp(
    ui      = appUI(),
    server  = appServer,
    onStart = makeAppOllamaOptionOnStart(ollamaBaseUrl)
  )
}

#' Build the app's onStart hook for a temporary Ollama URL
#'
#' The app runs after \code{runWMFMApp()} returns, so the option is set when
#' the app starts and restored when it stops, leaving the caller's session
#' unchanged.
#'
#' @param ollamaBaseUrl Character string or \code{NULL}.
#'
#' @return A function with no arguments, or \code{NULL} when
#'   \code{ollamaBaseUrl} is \code{NULL}.
#' @keywords internal
makeAppOllamaOptionOnStart = function(ollamaBaseUrl) {
  if (is.null(ollamaBaseUrl)) {
    return(NULL)
  }

  function() {
    oldOptions = options(wmfm.ollama_base_url = ollamaBaseUrl)
    shiny::onStop(function() options(oldOptions))
  }
}
