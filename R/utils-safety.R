#' Null-coalescing operator
#'
#' Returns \code{y} when \code{x} is \code{NULL}; otherwise returns \code{x}.
#' This is useful for providing defaults when optional values may be missing.
#'
#' @param x A value that may be \code{NULL}.
#' @param y A default value to use when \code{x} is \code{NULL}.
#'
#' @return If \code{x} is \code{NULL}, returns \code{y}; otherwise returns \code{x}.
#'
#' @name nullCoalesce
#' @aliases \\%||\\%
#' @keywords internal
NULL

#' @rdname nullCoalesce
`%||%` = function(x, y) {
  if (is.null(x)) {
    return(y)
  }
  x
}


#' Safely convert a scalar-like object to character text
#'
#' Converts a scalar-like object to a single character value suitable for prompt
#' construction. This helper handles common edge cases such as `NULL`, empty
#' vectors, factors, date-time objects, and single-element lists.
#'
#' @param x Object to convert.
#' @param naString Character string to return for missing or empty values.
#'   Defaults to `"NA"`.
#' @param trim Logical. Should surrounding whitespace be removed?
#'   Defaults to `TRUE`.
#' @param singleLine Logical. Should internal whitespace be collapsed to a single
#'   space? Defaults to `FALSE`.
#'
#' @return A character scalar.
#' @keywords internal
safeWmfmScalar = function(
    x,
    naString = "NA",
    trim = TRUE,
    singleLine = FALSE
) {

  if (!is.character(naString) || length(naString) != 1 || is.na(naString)) {
    stop("`naString` must be a non-missing character scalar.", call. = FALSE)
  }

  if (!is.logical(trim) || length(trim) != 1 || is.na(trim)) {
    stop("`trim` must be TRUE or FALSE.", call. = FALSE)
  }

  if (!is.logical(singleLine) || length(singleLine) != 1 || is.na(singleLine)) {
    stop("`singleLine` must be TRUE or FALSE.", call. = FALSE)
  }

  if (is.null(x) || length(x) == 0) {
    return(naString)
  }

  while (is.list(x) && length(x) == 1) {
    x = x[[1]]
    if (is.null(x) || length(x) == 0) {
      return(naString)
    }
  }

  x = x[[1]]

  if (inherits(x, "POSIXt")) {
    out = format(x, tz = "UTC", usetz = TRUE)
  } else if (inherits(x, "Date")) {
    out = format(x)
  } else if (is.factor(x)) {
    out = as.character(x)
  } else {
    out = as.character(x)
  }

  if (length(out) == 0 || is.na(out) || identical(out, "NA")) {
    return(naString)
  }

  if (isTRUE(trim)) {
    out = trimws(out)
  }

  if (!nzchar(out)) {
    return(naString)
  }

  if (isTRUE(singleLine)) {
    out = gsub("[[:space:]]+", " ", out)
  }

  out
}


#' Functions allowed in a derived-variable expression
#'
#' Derived variables are typed into the app, so only these functions and
#' operators may be used. `mean()`, `sd()`, `median()`, `min()`, `max()` and
#' `sum()` ignore missing values by default here, so that, for example,
#' `z = (x - mean(x)) / sd(x)` still works when `x` has missing values.
#'
#' @return A named list of functions.
#'
#' @keywords internal
wmfmDerivedVariableFunctions = function() {
  naRmByDefault = function(fn) {
    force(fn)
    function(..., na.rm = TRUE) fn(..., na.rm = na.rm)
  }

  operators = c(
    "(", "+", "-", "*", "/", "^", ":", "%%", "%/%", "%in%",
    "==", "!=", "<", "<=", ">", ">=", "&", "|", "!"
  )

  out = stats::setNames(lapply(operators, get, envir = baseenv()), operators)

  c(out, list(
    abs = base::abs,
    arcsin = base::asin,
    as.numeric = base::as.numeric,
    asin = base::asin,
    c = base::c,
    cumsum = base::cumsum,
    exp = base::exp,
    expm1 = base::expm1,
    factor = base::factor,
    I = base::I,
    ifelse = base::ifelse,
    is.na = base::is.na,
    length = base::length,
    log = base::log,
    log10 = base::log10,
    log1p = base::log1p,
    log2 = base::log2,
    max = naRmByDefault(base::max),
    mean = naRmByDefault(base::mean),
    median = naRmByDefault(stats::median),
    min = naRmByDefault(base::min),
    nrow = base::nrow,
    rep = base::rep,
    round = base::round,
    sd = naRmByDefault(stats::sd),
    seq_along = base::seq_along,
    seq_len = base::seq_len,
    sqrt = base::sqrt,
    sum = naRmByDefault(base::sum)
  ))
}

#' Check a derived-variable expression without evaluating it
#'
#' Walks the parsed right-hand side of a derived-variable assignment and
#' accepts only data-column names, `data`, `pi`, scalar numeric, logical and
#' character constants, and calls to the functions in
#' [wmfmDerivedVariableFunctions()].
#'
#' @param rhs A parsed expression (the right-hand side of the assignment).
#' @param variableNames Character vector of data-column names.
#'
#' @return A list with `ok` (logical) and `msg` (character scalar).
#'
#' @keywords internal
checkDerivedVariableExpression = function(rhs, variableNames) {
  allowedFunctions = names(wmfmDerivedVariableFunctions())
  allowedSymbols = c(variableNames, "data", "pi")
  state = new.env(parent = emptyenv())
  state$problems = character(0)

  addProblem = function(problem) {
    state$problems = c(state$problems, problem)
    invisible(NULL)
  }

  checkPart = function(part) {
    if (missing(part)) {
      return(invisible(NULL))
    }
    if (is.symbol(part)) {
      name = as.character(part)
      if (!name %in% allowedSymbols) {
        addProblem(paste0("unknown variable '", name, "'"))
      }
      return(invisible(NULL))
    }
    if (is.numeric(part) || is.logical(part) || is.character(part)) {
      if (length(part) != 1L) {
        addProblem("a non-scalar constant")
      }
      return(invisible(NULL))
    }
    if (is.call(part)) {
      head = part[[1]]
      if (!is.symbol(head)) {
        return(addProblem(paste0("'", deparseOneLine(head), "'")))
      }
      headName = as.character(head)
      if (!headName %in% allowedFunctions) {
        if (grepl("^[A-Za-z.]", headName)) {
          return(addProblem(paste0("the function '", headName, "()'")))
        }
        return(addProblem(paste0("'", headName, "'")))
      }
      args = as.list(part)[-1]
      for (i in seq_along(args)) {
        checkPart(args[[i]])
      }
      return(invisible(NULL))
    }
    addProblem(paste0("'", deparseOneLine(part), "'"))
  }

  checkPart(rhs)

  problems = unique(state$problems)
  if (length(problems) == 0) {
    return(list(ok = TRUE, msg = ""))
  }

  if (all(grepl("^unknown variable", problems))) {
    missingNames = sub("^unknown variable '(.*)'$", "\\1", problems)
    return(list(ok = FALSE, msg = paste("Unknown variable(s):", paste(missingNames, collapse = ", "))))
  }

  functionNames = setdiff(allowedFunctions, c("(", "arcsin"))
  functionNames = functionNames[grepl("^[A-Za-z]", functionNames)]
  list(ok = FALSE, msg = paste0(
    "A derived variable can't use ", paste(problems, collapse = ", "), ". ",
    "It may contain variable names, numbers, quoted text, arithmetic and comparison operators, ",
    "and the functions ", paste0(functionNames, "()", collapse = ", "), "."
  ))
}

#' Create a safe evaluation environment for derived-variable expressions
#'
#' Builds an environment that contains the columns of \code{data} and the
#' allowlisted functions from [wmfmDerivedVariableFunctions()]. This is
#' intended for evaluating the right-hand side (RHS) of user-entered
#' derived-variable assignments in a Shiny app without exposing powerful
#' functions like file I/O or system calls. Check the expression with
#' \code{checkDerivedVariableExpression()} first: the environment alone does
#' not stop, for example, `x$y` from reaching a function stored in the data.
#'
#' The returned environment contains:
#' \itemize{
#'   \item All columns of \code{data} as symbols.
#'   \item A symbol \code{data} bound to the full data frame.
#' }
#' Its parent holds only the allowlisted functions and operators, and that
#' environment's parent is the empty environment.
#'
#' @param data A data frame.
#'
#' @return An environment suitable for \code{eval(rhs, envir = env)}.
#'
#' @examples
#' df = data.frame(x = c(1, 4, 9, NA, 16))
#' env = makeSafeEvalEnv(df)
#' eval(parse(text = "log(x)"), envir = env)
#' eval(parse(text = "(x - mean(x)) / sd(x)"), envir = env)
#' eval(parse(text = "ifelse(x > 5, 'high', 'low')"), envir = env)
#'
#' @export
makeSafeEvalEnv = function(data) {
  # Functions live in a parent environment, so a data column called, say,
  # "log" does not hide log(): R skips non-functions when it looks up a call.
  functionEnv = new.env(parent = emptyenv())
  functions = wmfmDerivedVariableFunctions()
  for (nm in names(functions)) {
    functionEnv[[nm]] = functions[[nm]]
  }
  functionEnv[["pi"]] = base::pi

  env = new.env(parent = functionEnv)
  for (nm in names(data)) {
    env[[nm]] = data[[nm]]
  }
  env[["data"]] = data

  env
}
