#' Coerce a WMFM factor predictor without retaining ordered contrasts
#'
#' Variables placed in the Factors bucket are treated as nominal predictors.
#' Ordered factors therefore lose their ordered class and polynomial
#' contrasts, but keep their level order, so the first level remains the
#' baseline (e.g. `Fair` rather than the alphabetically first level).
#'
#' @param value A vector to treat as a nominal factor.
#'
#' @return An unordered factor.
#'
#' @keywords internal
#' @noRd
coerceWmfmFactor = function(value) {
  if (is.ordered(value)) {
    return(factor(value, levels = levels(value), ordered = FALSE))
  }

  if (is.factor(value)) {
    return(value)
  }

  factor(value)
}
