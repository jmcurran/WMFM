#' Functions allowed in a user-entered WMFM model formula
#'
#' Model formulas typed into the app are user input. `lm()` and `glm()`
#' evaluate every function call in a formula, so only these functions (plus
#' the formula operators) may appear. The list covers the transformations
#' WMFM recognises.
#'
#' @return A character vector of function names.
#'
#' @keywords internal
wmfmAllowedFormulaFunctions = function() {
  c(
    "I", "log", "log10", "log2", "log1p", "exp", "expm1",
    "sqrt", "abs", "asin", "factor", "poly"
  )
}

#' Operators allowed in a user-entered WMFM model formula
#'
#' @return A character vector of operator names.
#'
#' @keywords internal
wmfmAllowedFormulaOperators = function() {
  c("~", "+", "-", "*", "/", ":", "^", "(", "%in%")
}

#' Validate and build a user-entered model formula without evaluating it
#'
#' Parses `text` with [str2lang()], which never evaluates code, then checks
#' every part of the expression. Only data-column names, numeric and logical
#' constants, formula operators and the functions in
#' [wmfmAllowedFormulaFunctions()] are accepted. The formula is built only
#' after the check passes.
#'
#' `as.formula()` on a character string must never be used for user input:
#' it evaluates the text, so a formula box would run arbitrary R code.
#'
#' @param text Character scalar formula text, e.g. `"y ~ x1 + log(x2)"`.
#' @param variableNames Character vector of names that may be used as
#'   variables (normally the data column names).
#' @param env Environment to attach to the returned formula. Defaults to the
#'   caller's environment, as `as.formula()` would.
#'
#' @return A list with `ok` (logical), `msg` (character scalar) and
#'   `formula` (a two-sided formula when `ok` is `TRUE`, otherwise `NULL`).
#'
#' @keywords internal
parseWmfmFormulaText = function(text, variableNames, env = parent.frame()) {
  fail = function(msg) {
    list(ok = FALSE, msg = msg, formula = NULL)
  }

  text = trimws(as.character(text %||% ""))
  if (length(text) != 1 || is.na(text) || !nzchar(text)) {
    return(fail("Enter a model formula, e.g. y ~ x1 + x2"))
  }

  expr = tryCatch(str2lang(text), error = function(e) NULL)
  if (is.null(expr)) {
    return(fail("Formula is not syntactically valid."))
  }

  if (!is.call(expr) || !identical(expr[[1]], as.name("~")) || length(expr) != 3L) {
    return(fail("The formula needs a response and predictors, e.g. y ~ x1 + x2"))
  }

  allowedFunctions = c(wmfmAllowedFormulaOperators(), wmfmAllowedFormulaFunctions())
  state = new.env(parent = emptyenv())
  state$problems = character(0)

  checkPart = function(part) {
    if (missing(part)) {
      return(invisible(NULL))
    }

    if (is.symbol(part)) {
      name = as.character(part)
      if (identical(name, ".")) {
        state$problems = c(state$problems, "'.' (list the predictors by name instead)")
      } else if (!name %in% variableNames) {
        state$problems = c(state$problems, paste0("unknown variable '", name, "'"))
      }
      return(invisible(NULL))
    }

    if (is.numeric(part) || is.logical(part)) {
      if (length(part) != 1L) {
        state$problems = c(state$problems, "a non-scalar constant")
      }
      return(invisible(NULL))
    }

    if (is.call(part)) {
      head = part[[1]]
      if (!is.symbol(head)) {
        state$problems = c(state$problems, paste0("'", deparseOneLine(head), "'"))
        return(invisible(NULL))
      }

      headName = as.character(head)
      if (!headName %in% allowedFunctions) {
        state$problems = c(state$problems, paste0("the function '", headName, "()'"))
        return(invisible(NULL))
      }

      args = as.list(part)[-1]
      for (i in seq_along(args)) {
        checkPart(args[[i]])
      }
      return(invisible(NULL))
    }

    state$problems = c(state$problems, paste0("'", deparseOneLine(part), "'"))
    invisible(NULL)
  }

  checkPart(expr[[2]])
  checkPart(expr[[3]])

  problems = state$problems
  if (length(problems) > 0) {
    unknownVariables = grepl("^unknown variable", problems)
    if (all(unknownVariables)) {
      missingNames = sub("^unknown variable '(.*)'$", "\\1", problems)
      return(fail(paste("Unknown variable(s):", paste(unique(missingNames), collapse = ", "))))
    }

    return(fail(paste0(
      "The formula can't use ", paste(unique(problems), collapse = ", "), ". ",
      "Formulas may contain variable names, numbers, the operators ",
      "+ - * / : ^ ( ), and the functions ",
      paste0(wmfmAllowedFormulaFunctions(), "()", collapse = ", "), "."
    )))
  }

  # Safe now: every call in `expr` is a formula operator or an allowlisted
  # function, and evaluating `~` itself only quotes its arguments.
  modelFormula = eval(expr, baseenv())
  environment(modelFormula) = env

  list(ok = TRUE, msg = "Formula OK.", formula = modelFormula)
}
