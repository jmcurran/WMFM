#' Format a variable name or factor level for the TeX model formula
#'
#' Wraps the text in \code{\\text{}} so that MathJax shows it literally:
#' underscores and other characters in column names would otherwise be read
#' as TeX (\code{exam_mark_i} is a double-subscript error). Backslashes,
#' braces and dollar signs, which could break out of \code{\\text{}}, are
#' removed; the display is for reading only.
#'
#' @param x Character scalar.
#' @param quote Logical; whether to wrap the text in double quotes (used for
#'   factor levels).
#'
#' @return Character scalar containing TeX.
#' @keywords internal
formatModelFormulaTexText = function(x, quote = FALSE) {
  x = gsub("[\\\\{}$]", "", as.character(x %||% ""))
  if (isTRUE(quote)) {
    x = paste0("\"", x, "\"")
  }
  paste0("\\text{", x, "}")
}

#' Build the TeX for the symbolic model formula
#'
#' Writes the fitted model as \code{E[y_i | x_i] = beta_0 + ...} (or the
#' logit/log link for logistic and Poisson models), with one indicator term
#' per non-reference factor level. Long formulas use an \code{align*}
#' environment, one term per line.
#'
#' @param m A fitted \code{lm} or \code{glm} object.
#'
#' @return Character scalar of TeX, including the \code{$$} delimiters.
#' @keywords internal
buildModelFormulaTex = function(m) {
  mf = model.frame(m)
  texName = function(x) formatModelFormulaTexText(x)
  texLevel = function(x) formatModelFormulaTexText(x, quote = TRUE)
  indicator = function(...) paste0("\\mathbf{1}\\{ ", paste(..., sep = ", "), " \\}")
  levelCondition = function(v, lvl) paste0(texName(v), "_i = ", texLevel(lvl))

  response = names(mf)[1]

  # Terms object gives us main effects + interactions. Term labels keep the
  # backticks around non-syntactic names, but model-frame columns don't.
  unquote = function(x) sub("^`(.*)`$", "\\1", x)
  tt = terms(m)
  termLabels = attr(tt, "term.labels")
  mainLabels = unquote(termLabels[!grepl(":", termLabels)])
  intLabels = termLabels[grepl(":", termLabels)]

  termsTex = c("\\beta_0")
  betaIdx = 1L
  addTerm = function(body) {
    termsTex <<- c(termsTex, paste0("\\beta_", betaIdx, " \\times ", body))
    betaIdx <<- betaIdx + 1L
  }

  # ----- Main effects -----
  for (v in mainLabels) {
    x = mf[[v]]

    if (is.factor(x)) {
      # One indicator per non-reference level
      for (lvl in levels(x)[-1]) {
        addTerm(indicator(levelCondition(v, lvl)))
      }
    } else {
      addTerm(paste0(texName(v), "_i"))
    }
  }

  # ----- Interaction terms -----
  for (lbl in intLabels) {
    vars = unquote(strsplit(lbl, ":", fixed = TRUE)[[1]])

    if (length(vars) == 2) {
      v1 = vars[1]
      v2 = vars[2]
      isFac1 = is.factor(mf[[v1]])
      isFac2 = is.factor(mf[[v2]])

      if (!isFac1 && !isFac2) {
        addTerm(paste0(texName(v1), "_i \\times ", texName(v2), "_i"))
      } else if (isFac1 && !isFac2) {
        for (lvl1 in levels(mf[[v1]])[-1]) {
          addTerm(paste0(texName(v2), "_i \\times ", indicator(levelCondition(v1, lvl1))))
        }
      } else if (!isFac1 && isFac2) {
        for (lvl2 in levels(mf[[v2]])[-1]) {
          addTerm(paste0(texName(v1), "_i \\times ", indicator(levelCondition(v2, lvl2))))
        }
      } else {
        for (lvl1 in levels(mf[[v1]])[-1]) {
          for (lvl2 in levels(mf[[v2]])[-1]) {
            addTerm(indicator(levelCondition(v1, lvl1), levelCondition(v2, lvl2)))
          }
        }
      }
    } else if (length(vars) == 3) {
      # For readability, a compact generic product term whether the variables
      # are factors or numeric.
      addTerm(paste(paste0(vapply(vars, texName, character(1)), "_i"), collapse = " \\times "))
    }
    # Higher-order (4-way+) interactions are not shown.
  }

  # ----- LHS: depends on model type -----
  expectation = function() {
    conditionText = if (length(mainLabels) > 0) {
      paste0(" \\mid ", paste0(vapply(mainLabels, texName, character(1)), "_i", collapse = ", "))
    } else {
      ""
    }
    paste0("\\mathrm{E}[", texName(response), "_i", conditionText, "]")
  }

  lhs = expectation()
  if (inherits(m, "glm")) {
    fam = m$family$family
    link = m$family$link

    if (fam == "binomial" && link == "logit") {
      lhs = "\\operatorname{logit}(p_i)"
    } else if (fam == "poisson" && link == "log") {
      lhs = "\\log(\\mu_i)"
    }
  }

  # ----- Layout: single line vs align* for long formulas -----
  if (length(termsTex) <= 3) {
    return(paste0("$$\n", lhs, " = ", paste(termsTex, collapse = " + "), "\n$$"))
  }

  firstLine = paste0(lhs, " &= ", termsTex[1])
  otherLines = paste0(" &+ ", termsTex[-1], collapse = " \\\\\n")
  paste0(
    "$$\n\\begin{align*}\n",
    firstLine, " \\\\\n", otherLines,
    "\n\\end{align*}\n$$"
  )
}
