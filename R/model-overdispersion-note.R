#' Assess over-dispersion in a Poisson model
#'
#' Uses the residual deviance goodness-of-fit check: for a Poisson model that
#' describes the variation in the counts well, the residual deviance is close
#' to its degrees of freedom. The counts are treated as substantially
#' over-dispersed when the deviance is more than 1.5 times its degrees of
#' freedom and the goodness-of-fit test (deviance compared with a chi-squared
#' distribution) gives a p-value below 0.05. Requiring both stops very large
#' data sets being flagged for slight extra variation.
#'
#' @param model A fitted model object.
#'
#' @return A list with `overdispersed` (logical), `deviance`, `df`, `ratio`
#'   and `pValue`, or `NULL` when the model is not a supported Poisson model.
#' @keywords internal
#' @noRd
assessPoissonOverdispersion = function(model) {
  if (!inherits(model, "glm") || !isTRUE(isSupportedPoissonModel(model = model))) {
    return(NULL)
  }

  deviance = suppressWarnings(as.numeric(model$deviance))
  df = suppressWarnings(as.numeric(model$df.residual))
  if (length(deviance) != 1L || length(df) != 1L ||
      !is.finite(deviance) || !is.finite(df) || df <= 0) {
    return(NULL)
  }

  ratio = deviance / df
  pValue = stats::pchisq(deviance, df = df, lower.tail = FALSE)

  list(
    overdispersed = ratio > 1.5 && pValue < 0.05,
    deviance = deviance,
    df = df,
    ratio = ratio,
    pValue = pValue
  )
}

#' Build a note on over-dispersion for a Poisson explanation
#'
#' States that the counts vary more than the model assumes, and what that
#' means for the confidence intervals. It does not suggest a different model.
#'
#' @param model A fitted model object.
#'
#' @return A character scalar, empty when no note is needed.
#' @keywords internal
#' @noRd
buildPoissonOverdispersionNote = function(model) {
  check = assessPoissonOverdispersion(model)
  if (!is.list(check) || !isTRUE(check$overdispersed)) {
    return("")
  }

  responseName = names(stats::model.frame(model))[[1]]
  dfText = format(round(check$df), big.mark = ",", trim = TRUE)

  paste0(
    "The counts of ", responseName, " vary more than this model assumes: ",
    "the residual deviance is ", format(round(check$deviance), big.mark = ",", trim = TRUE),
    " on ", dfText, " degrees of freedom, when a model that described the variation well would give a value close to ",
    dfText, ". ",
    "The confidence intervals above are therefore likely to be too narrow, so the evidence is weaker than they suggest."
  )
}
