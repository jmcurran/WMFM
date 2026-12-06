#' Register symbolic model formula observers
#'
#' Wires the symbolic model formula output for the fitted model tab.
#'
#' @param output Shiny output object.
#' @param modelFit Reactive value containing the fitted model.
#'
#' @return Invisibly returns NULL.
#'
#' @keywords internal
registerModelFormulaObservers = function(output, modelFit) {
  # -------------------------------------------------------------------
  # Symbolic model formula (LaTeX via MathJax)
  # -------------------------------------------------------------------
  output$model_formula = renderUI({
    m = modelFit()
    if (is.null(m)) {
      return(helpText("Fit a model to see the model formula."))
    }

    # Plain text, not HTML(): Shiny escapes it, so a column name can't inject
    # markup, and MathJax reads the formula from the page text.
    withMathJax(buildModelFormulaTex(m))
  })


  invisible(NULL)
}
