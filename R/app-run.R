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
  startupMessage = wmfmDeploymentStartupMessage()
  if (!is.null(startupMessage)) {
    message(startupMessage)
  }

  shiny::shinyApp(
    ui      = appUI(),
    server  = appServer,
    onStart = makeAppOllamaOptionOnStart(ollamaBaseUrl)
  )
}

#' Describe how WMFM decided whether it is deployed
#'
#' Written to the console (the server log, when deployed) as the app starts, so
#' an administrator can check that a deployed app really is running in
#' deployed mode. Interactive desktop sessions get no message.
#'
#' @param deployment A list from \code{wmfmDeploymentSignal()}.
#' @param isInteractive Logical scalar; whether R is running interactively.
#'
#' @return A character scalar, or \code{NULL} when there is nothing to say.
#' @keywords internal
wmfmDeploymentStartupMessage = function(
    deployment = wmfmDeploymentSignal(),
    isInteractive = interactive()
) {
  if (isTRUE(deployment$deployed)) {
    return(paste0(
      "WMFM is running as a deployed app (detected from ", deployment$signal,
      "). Browser users can't enter API keys or change providers."
    ))
  }

  if (isInteractive) {
    return(NULL)
  }

  paste0(
    "WMFM is running as a local desktop app, so browser users can enter API ",
    "keys and change providers. If this app is served to other people, set ",
    "the environment variable WMFM_DEPLOYED_APP=1."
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
