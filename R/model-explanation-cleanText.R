#' Clean generated explanation text before deterministic processing
#'
#' Removes simple LLM formatting artifacts that can leak into the visible
#' explanation, such as leading `Answer`, `Answer:`, or `Answer -` tokens.
#' This is a deterministic surface cleanup step. It does not rewrite the
#' statistical content of the explanation.
#'
#' @param text Character vector of explanation text.
#'
#' @return A character vector with formatting artifacts removed.
#' @export
cleanExplanationText = function(text) {

  if (is.null(text)) {
    return(NULL)
  }

  if (!is.character(text)) {
    stop("`text` must be a character vector or NULL.", call. = FALSE)
  }

  cleaned = text
  keep = !is.na(cleaned)

  cleaned[keep] = gsub(
    pattern = paste0(
      "(^|(?<=[.!?][[:space:]])|(?<=[.!?]\\n)|(?<=\\n))",
      "[[:space:]]*",
      "(?:[#>*_`~-]+[[:space:]]*)*",
      "answer",
      "(?:[[:space:]]+to[[:space:]]+the[[:space:]]+research[[:space:]]+question)?",
      "\\b",
      "[[:space:]]*(?::|-|--|\\.)?",
      "[[:space:]]*",
      "(?:[#>*_`~-]+[[:space:]]*)*"
    ),
    replacement = "\\1",
    x = cleaned[keep],
    perl = TRUE,
    ignore.case = TRUE
  )

  cleaned[keep] = trimws(cleaned[keep])
  cleaned
}

#' Post-process generated explanation text before display
#'
#' Applies deterministic surface-level cleanup to generated explanation text.
#' This step is deliberately conservative: it removes known formatting
#' artifacts, standardises a small set of recurring pedagogical phrasing
#' problems, and avoids changing numeric values or statistical meaning.
#'
#' @param text Character vector of explanation text.
#' @param audit Optional explanation audit object. Reserved for future
#'   audit-aware cleanup rules.
#' @param debug Logical. If `TRUE`, return the original text, processed text,
#'   and the names of deterministic rules that changed the text.
#'
#' @return A character vector with deterministic surface cleanup applied, or a
#'   list with `original`, `processed`, and `rulesApplied` when `debug = TRUE`.
#' @export
postProcessExplanationText = function(text, audit = NULL, debug = FALSE) {

  if (is.null(text)) {
    if (isTRUE(debug)) {
      return(list(
        original = NULL,
        processed = NULL,
        rulesApplied = character(0)
      ))
    }

    return(NULL)
  }

  if (!is.character(text)) {
    stop("`text` must be a character vector or NULL.", call. = FALSE)
  }

  if (!is.logical(debug) || length(debug) != 1 || is.na(debug)) {
    stop("`debug` must be TRUE or FALSE.", call. = FALSE)
  }

  original = text
  cleaned = cleanExplanationText(text)
  rulesApplied = character(0)

  processed = postProcessApplyRule(
    text = cleaned,
    ruleName = "cleanExplanationText",
    ruleFunction = function(x) {
      x
    },
    rulesApplied = rulesApplied,
    previous = original
  )
  cleaned = processed$text
  rulesApplied = processed$rulesApplied

  processed = postProcessApplyRule(
    text = cleaned,
    ruleName = "escapedDollarSigns",
    ruleFunction = postProcessEscapedDollarSigns,
    rulesApplied = rulesApplied
  )
  cleaned = processed$text
  rulesApplied = processed$rulesApplied

  processed = postProcessApplyRule(
    text = cleaned,
    ruleName = "unitChangePhrasing",
    ruleFunction = postProcessUnitChangePhrasing,
    rulesApplied = rulesApplied
  )
  cleaned = processed$text
  rulesApplied = processed$rulesApplied

  processed = postProcessApplyRule(
    text = cleaned,
    ruleName = "verbalFractions",
    ruleFunction = postProcessVerbalFractions,
    rulesApplied = rulesApplied
  )
  cleaned = processed$text
  rulesApplied = processed$rulesApplied

  processed = postProcessApplyRule(
    text = cleaned,
    ruleName = "confidenceIntervalTerminology",
    ruleFunction = postProcessConfidenceIntervalTerminology,
    rulesApplied = rulesApplied
  )
  cleaned = processed$text
  rulesApplied = processed$rulesApplied

  processed = postProcessApplyRule(
    text = cleaned,
    ruleName = "studentFacingPolish",
    ruleFunction = postProcessStudentFacingPolish,
    rulesApplied = rulesApplied
  )
  cleaned = processed$text
  rulesApplied = processed$rulesApplied

  processed = postProcessApplyRule(
    text = cleaned,
    ruleName = "modelMechanismLanguage",
    ruleFunction = postProcessModelMechanismLanguage,
    rulesApplied = rulesApplied
  )
  cleaned = processed$text
  rulesApplied = processed$rulesApplied

  processed = postProcessApplyRule(
    text = cleaned,
    ruleName = "logLogPercentageLanguage",
    ruleFunction = postProcessLogLogPercentageLanguage,
    rulesApplied = rulesApplied,
    preserveNumericTokens = FALSE
  )
  cleaned = processed$text
  rulesApplied = processed$rulesApplied

  processed = postProcessApplyRule(
    text = cleaned,
    ruleName = "sentenceOpenings",
    ruleFunction = postProcessSentenceOpenings,
    rulesApplied = rulesApplied
  )
  cleaned = processed$text
  rulesApplied = processed$rulesApplied

  processed = postProcessApplyRule(
    text = cleaned,
    ruleName = "longSentencePatterns",
    ruleFunction = postProcessLongSentencePatterns,
    rulesApplied = rulesApplied
  )
  cleaned = processed$text
  rulesApplied = processed$rulesApplied

  processed = postProcessApplyRule(
    text = cleaned,
    ruleName = "grammarCleanup",
    ruleFunction = postProcessGrammarCleanup,
    rulesApplied = rulesApplied
  )
  cleaned = processed$text
  rulesApplied = processed$rulesApplied

  processed = postProcessApplyRule(
    text = cleaned,
    ruleName = "whitespace",
    ruleFunction = postProcessWhitespace,
    rulesApplied = rulesApplied
  )
  cleaned = processed$text
  rulesApplied = processed$rulesApplied

  if (isTRUE(debug)) {
    return(list(
      original = original,
      processed = cleaned,
      rulesApplied = rulesApplied
    ))
  }

  cleaned
}

#' Remove escaped dollar-sign artefacts from explanation text
#'
#' Language-model responses can sometimes contain Markdown-escaped dollar signs
#' such as `\$2400`. In ordinary student-facing prose those backslashes are
#' visible artefacts, so this helper removes only the escape character and leaves
#' the currency symbol and number unchanged.
#'
#' @param text Character vector of explanation text.
#'
#' @return A character vector with literal `\$` changed to `$`.
#' @keywords internal
postProcessEscapedDollarSigns = function(text) {
  gsub("\\$", "$", text, fixed = TRUE)
}


#' Polish recurring student-facing explanation wording
#'
#' Applies conservative surface cleanup for common explanation wording artefacts
#' that do not change numeric values or statistical meaning.
#'
#' @param text Character vector of explanation text.
#'
#' @return A character vector with recurring wording artefacts cleaned up.
#' @keywords internal
postProcessStudentFacingPolish = function(text) {
  text = gsub(
    pattern = "\\b([0-9]+(?:\\.[0-9]+)?)[[:space:]]+%",
    replacement = "\\1%",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b([A-Za-z]+)-times\\b",
    replacement = "\\1 times",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b([0-9]+(?:\\.[0-9]+)?)-times\\b",
    replacement = "\\1 times",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b([Tt]he research question is answered by showing that|[Tt]his answers the research question by showing that),?[[:space:]]+on average,?[[:space:]]+",
    replacement = "Overall, on average, ",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b([Tt]he research question is answered by showing that|[Tt]his answers the research question by showing that),?[[:space:]]+",
    replacement = "Overall, ",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\bOverall, on average, ([^.?!]+)[.] each\\b",
    replacement = "Overall, on average, \\1. Each",
    x = text,
    perl = TRUE
  )

  text = gsub(". each", ". Each", text, fixed = TRUE)
  text = gsub(". overall", ". Overall", text, fixed = TRUE)
  text = gsub(". for every", ". For every", text, fixed = TRUE)
  text = gsub(". if ", ". If ", text, fixed = TRUE)
  text = gsub("? each", "? Each", text, fixed = TRUE)
  text = gsub("? overall", "? Overall", text, fixed = TRUE)

  text
}


#' Apply a post-processing rule and record whether it changed text
#'
#' @param text Character vector.
#' @param ruleName Character scalar naming the rule.
#' @param ruleFunction Function that accepts and returns a character vector.
#' @param rulesApplied Character vector of rule names already applied.
#' @param previous Optional previous text to compare against instead of `text`.
#'
#' @return A list with `text` and `rulesApplied`.
#' @keywords internal
postProcessApplyRule = function(text,
                                 ruleName,
                                 ruleFunction,
                                 rulesApplied,
                                 previous = text,
                                 preserveNumericTokens = TRUE) {
  changed = ruleFunction(text)

  if (preserveNumericTokens &&
      !postProcessPreservesNumericTokens(previous, changed)) {
    changed = previous
  }

  if (!identical(changed, previous)) {
    rulesApplied = unique(c(rulesApplied, ruleName))
  }

  list(
    text = changed,
    rulesApplied = rulesApplied
  )
}


#' Check whether numeric tokens are preserved by a rewrite
#'
#' @param before Character vector before a deterministic rewrite.
#' @param after Character vector after a deterministic rewrite.
#'
#' @return `TRUE` when every numeric token in `before` is still present in the
#'   matching element of `after`; otherwise `FALSE`.
#' @keywords internal
postProcessPreservesNumericTokens = function(before, after) {
  if (length(before) != length(after)) {
    return(FALSE)
  }

  for (i in seq_along(before)) {
    beforeText = before[[i]]
    afterText = after[[i]]

    if (is.na(beforeText) || is.na(afterText)) {
      if (!identical(beforeText, afterText)) {
        return(FALSE)
      }

      next
    }

    numericTokens = postProcessExtractNumericTokens(beforeText)

    for (numericToken in numericTokens) {
      if (!grepl(numericToken, afterText, fixed = TRUE)) {
        return(FALSE)
      }
    }
  }

  TRUE
}

#' Extract numeric tokens from explanation text
#'
#' @param text Character scalar.
#'
#' @return A character vector of numeric tokens.
#' @keywords internal
postProcessExtractNumericTokens = function(text) {
  matches = gregexpr(
    pattern = "(?<![0-9])[-+]?[0-9]+(?:\\.[0-9]+)?(?:[eE][-+]?[0-9]+)?%?",
    text = text,
    perl = TRUE
  )

  out = regmatches(text, matches)[[1]]

  if (length(out) == 1 && identical(out, character(0))) {
    return(character(0))
  }

  unique(out)
}
#' Standardise recurring unit-change phrasing
#'
#' @param text Character vector.
#'
#' @return A character vector with safer unit-change phrasing.
#' @keywords internal
postProcessUnitChangePhrasing = function(text) {
  text = gsub(
    pattern = "\\b[Aa] one-(?!unit\\b)([[:alnum:]_.-]+) (?:rise|increase) multiplies the ([^.]+?) by\\b",
    replacement = "If \\1 increases by one unit, the \\2 is multiplied by",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Aa] one-(?!unit\\b)([[:alnum:]_.-]+) (?:rise|increase)\\b",
    replacement = "If \\1 increases by one unit,",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Oo]ne-(?!unit\\b)([[:alnum:]_.-]+) (?:rise|increase)\\b",
    replacement = "an increase of one unit in \\1",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Aa] one-unit increase in ([[:alnum:]_.]+) multiplies the ([^.]+?) by\\b",
    replacement = "If \\1 increases by one unit, the \\2 is multiplied by",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Aa] one-unit rise in ([[:alnum:]_.]+) multiplies the ([^.]+?) by\\b",
    replacement = "If \\1 increases by one unit, the \\2 is multiplied by",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Ff]or a one-unit increase in ([[:alnum:]_.]+),",
    replacement = "If \\1 increases by one unit,",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Ff]or a one-unit rise in ([[:alnum:]_.]+),",
    replacement = "If \\1 increases by one unit,",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Aa] one-unit increase in ([[:alnum:]_.]+)\\b",
    replacement = "If \\1 increases by one unit,",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Aa] one-unit rise in ([[:alnum:]_.]+)\\b",
    replacement = "If \\1 increases by one unit,",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Ff]or a one-unit increase in ([[:alnum:]_.]+),",
    replacement = "If \\1 increases by one unit,",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Oo]ne-unit increase in ([[:alnum:]_.]+)\\b",
    replacement = "an increase of one unit in \\1",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Oo]ne-unit rise in ([[:alnum:]_.]+)\\b",
    replacement = "an increase of one unit in \\1",
    x = text,
    perl = TRUE
  )

  text
}

#' Replace verbal fractions in numeric contexts
#'
#' @param text Character vector.
#'
#' @return A character vector with verbal fractions replaced by percentages.
#' @keywords internal
postProcessVerbalFractions = function(text) {
  replacements = c(
    "one-third" = "about 33%",
    "two-thirds" = "about 67%",
    "three-quarters" = "about 75%",
    "one-quarter" = "about 25%",
    "a quarter" = "about 25%",
    "one-fifth" = "about 20%",
    "a fifth" = "about 20%",
    "four-fifths" = "about 80%",
    "one half" = "about 50%",
    "one-half" = "about 50%",
    "a half" = "about 50%"
  )

  for (patternText in names(replacements)) {
    text = gsub(
      pattern = paste0("\\b", patternText, "\\b"),
      replacement = replacements[[patternText]],
      x = text,
      perl = TRUE,
      ignore.case = TRUE
    )
  }

  text
}

#' Standardise recurring confidence interval terminology
#'
#' @param text Character vector.
#' @return A character vector with safer confidence interval terminology.
#' @keywords internal
postProcessConfidenceIntervalTerminology = function(text) {
  numberPattern = "(-?\\d+(?:\\.\\d+)?)"
  percentPattern = "(\\d+(?:\\.\\d+)?)"
  nonBreakingSpace = intToUtf8(0x00A0)
  narrowNonBreakingSpace = intToUtf8(0x202F)

  text = gsub(nonBreakingSpace, " ", text, fixed = TRUE)
  text = gsub(narrowNonBreakingSpace, " ", text, fixed = TRUE)
  spacePattern = "[[:space:]]*"
  # The dashes are literal UTF-8 characters so that the pattern itself puts
  # the regular-expression engine in UTF-8 mode.
  separatorPattern = paste0(
    spacePattern,
    "(?:-|", intToUtf8(0x2013), "|", intToUtf8(0x2014), "|to)",
    spacePattern
  )

  compactCiPattern = paste0(
    "\\b",
    percentPattern,
    spacePattern,
    "%",
    spacePattern,
    "(?:CI|C\\.I\\.|c\\.i\\.|confidence interval)",
    spacePattern,
    "(?::)?",
    spacePattern,
    "\\[?",
    numberPattern,
    separatorPattern,
    numberPattern,
    "\\]?"
  )

  text = gsub(
    pattern = compactCiPattern,
    replacement = "\\1% confidence interval \\2 to \\3",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = "\\b(\\d+(?:\\.\\d+)?%)[[:space:]]*(?:c\\.i\\.|C\\.I\\.|CI)(?=[[:space:][:punct:]]|$)",
    replacement = "\\1 confidence interval",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = "\\b[Mm]ultiplicative confidence interval(s?)\\b",
    replacement = "confidence interval\\1 for the multiplier",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Mm]ultiplicative confidence limit(s?)\\b",
    replacement = "confidence limit\\1 for the multiplier",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Mm]ultiplicative interval(s?)\\b",
    replacement = "interval\\1 for the multiplier",
    x = text,
    perl = TRUE
  )

  text
}

#' Remove a small set of model-mechanism phrasings
#'
#' @param text Character vector.
#' @return A character vector with recurring technical leakage reduced.
#' @keywords internal
postProcessModelMechanismLanguage = function(text) {
  text = gsub(
    pattern = "\\b[Tt]he interaction term makes the ([^.]+?) steeper in ([^.]+?) than in ([^.]+?)\\.",
    replacement = "The \\1 is steeper in \\2 than in \\3.",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Tt]he interaction term makes the ([^.]+?) steeper in ([^.]+?)\\.",
    replacement = "The \\1 is steeper in \\2.",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Tt]he interaction term shows that\\b",
    replacement = "The data suggest that",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Tt]he coefficient for ([[:alnum:]_.]+) shows that\\b",
    replacement = "The results suggest that \\1",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Tt]he slope for ([[:alnum:]_.]+) shows that\\b",
    replacement = "The results suggest that \\1",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Ii]nteraction term\\b",
    replacement = "combined pattern",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Cc]oefficient\\b",
    replacement = "estimated change",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Ii]ntercept\\b",
    replacement = "starting estimate",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Ss]lope\\b",
    replacement = "change pattern",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Pp]arameter\\b",
    replacement = "estimated quantity",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Ll]inear model\\b",
    replacement = "model",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Rr]egression model\\b",
    replacement = "model",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Ff]itted model\\b",
    replacement = "model",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "Both ([^.]*) were analyzed on a log scale\\.",
    replacement = "This means the relationship is interpreted through proportional changes rather than ordinary unit changes.",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "Both ([^.]*) were analysed on a log scale\\.",
    replacement = "This means the relationship is interpreted through proportional changes rather than ordinary unit changes.",
    x = text,
    perl = TRUE
  )
  text = gsub(
    pattern = "\\b(?:[Tt]his|[Tt]he) (?:model|relationship) (?:was|is) (?:fitted|modelled|modeled|analysed|analyzed) on a log scale\\.",
    replacement = "This means the relationship is interpreted through proportional changes rather than ordinary unit changes.",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Tt]his (?:was|is) (?:modelled|modeled|analysed|analyzed) on a log scale\\.",
    replacement = "This means the relationship is interpreted through proportional changes rather than ordinary unit changes.",
    x = text,
    perl = TRUE
  )

  text
}


#' Replace raw log-log interpretation wording with percentage-change language
#'
#' @param text Character vector.
#' @return A character vector with common student-facing log-log wording
#'   rewritten on the percentage-change scale.
#' @keywords internal
postProcessLogLogPercentageLanguage = function(text) {

  rewriteAdjustedEstimate = function(oneText) {
    if (is.na(oneText)) {
      return(NA_character_)
    }

    pattern = paste0(
      "The adjusted estimate is[[:space:]]+[0-9.]+[[:space:]]+",
      "\\(95%[[:space:]]+confidence interval:?[[:space:]]+",
      "\\[?([0-9.]+)[^0-9]+([0-9.]+)\\]?\\),[[:space:]]+",
      "meaning that values in this narrow range are all consistent with the data\\."
    )

    gsub(
      pattern = pattern,
      replacement = paste0(
        "Values between about \\1% and \\2% per 1% increase ",
        "are consistent with the data."
      ),
      x = oneText,
      perl = TRUE,
      ignore.case = TRUE
    )
  }

  text = vapply(text, rewriteAdjustedEstimate, character(1), USE.NAMES = FALSE)

  text = gsub(
    pattern = paste0(
      "The model estimate for the change pattern relating ",
      "log\\(([^)]+)\\) to log\\(([^)]+)\\) is[[:space:]]+",
      "[0-9.]+[[:space:]]+",
      "\\(95%[[:space:]]+confidence interval:?[[:space:]]+",
      "\\[?([0-9.]+)[^0-9]+([0-9.]+)\\]?\\)\\."
    ),
    replacement = paste0(
      "A 1% increase in \\1 is associated with about a proportional increase ",
      "in \\2. Values between about \\3% and \\4% per 1% increase ",
      "are consistent with the data."
    ),
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = paste0(
      "[[:space:]]*",
      "(?:On the log scale used here, )?",
      "this means that as log-([[:alnum:]_]+) increases by one unit, ",
      "log-([[:alnum:]_]+) is expected to increase by about ",
      "([-+]?[0-9]+(?:\\.[0-9]+)?) units\\."
    ),
    replacement = " A 1% increase in \\1 is associated with about a \\3% increase in expected \\2.",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = paste0(
      "[[:space:]]*",
      "On the log scale used here, as log-([[:alnum:]_]+) increases by one unit, ",
      "log-([[:alnum:]_]+) is expected to increase by about ",
      "([-+]?[0-9]+(?:\\.[0-9]+)?) units\\."
    ),
    replacement = " A 1% increase in \\1 is associated with about a \\3% increase in expected \\2.",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = paste0(
      "[[:space:]]*",
      "meaning that on the log scale, each an increase of one unit in ",
      "log[[:space:]]+([[:alnum:]_]+) is associated with an increase of about ",
      "([-+]?[0-9]+(?:\\.[0-9]+)?) units in log[[:space:]]+([[:alnum:]_]+)\\."
    ),
    replacement = " A 1% increase in \\1 is associated with about a \\2% increase in expected \\3.",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = paste0(
      "The outcome is the logarithm of ([^,]+), ",
      "and the predictor of interest is the logarithm of ([^.]+)\\."
    ),
    replacement = paste0(
      "The outcome is \\1, and the predictor of interest is \\2. ",
      "Because the fitted relationship is log-log, effects are best interpreted ",
      "as percentage changes."
    ),
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = paste0(
      "The analysis examined the relationship between ",
      "([^()]+?) \\(measured in ([^,]+), on a log scale\\) and ",
      "([^()]+?) \\(also on a log scale\\)"
    ),
    replacement = "The analysis examined how percentage changes in \\1 (measured in \\2) are associated with percentage changes in \\3",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = paste0(
      "The analysis examined the relationship between ",
      "([^()]+?) \\(on a log scale\\) and ",
      "([^()]+?) \\(also on a log scale\\)"
    ),
    replacement = "The analysis examined how percentage changes in \\1 are associated with percentage changes in \\2",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = paste0(
      "[[:space:]]*For example,[[:space:]]+doubling ",
      "(?:the )?[^.]+? corresponds to nearly doubling ",
      "(?:the )?[^.]+?\\."
    ),
    replacement = "",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text
}

#' Improve recurring sentence openings that foreground model mechanics
#'
#' @param text Character vector.
#' @return A character vector with student-facing sentence openings.
#' @keywords internal
postProcessSentenceOpenings = function(text) {
  numberPattern = "[-+]?[0-9]+(?:\\.[0-9]+)?(?:[eE][-+]?[0-9]+)?%?"

  text = gsub(
    pattern = "^The question asks whether[[:space:]]+",
    replacement = "We want to know whether ",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "^This question is about[[:space:]]+",
    replacement = "We want to know about ",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "^The aim is to[[:space:]]+",
    replacement = "We want to ",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Ii]n (?:a|this|the) model that predicts [^,]+, the relationship\\b",
    replacement = "The relationship",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Ii]n (?:this|the) model, the relationship\\b",
    replacement = "The relationship",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Ii]n the fitted model, the relationship\\b",
    replacement = "The relationship",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = "\\b[Bb]ased on the (?:fitted )?model,",
    replacement = "Based on the results,",
    x = text,
    perl = TRUE
  )

  text = gsub(
    pattern = paste0("\\b[Tt]he model predicts (", numberPattern, ") for ([^.]+)\\."),
    replacement = "For \\2, the expected value is \\1.",
    x = text,
    perl = TRUE
  )

  text
}

#' Split recurring long sentence patterns without changing values
#'
#' @param text Character vector.
#' @return A character vector with a few long sentence patterns split.
#' @keywords internal
postProcessLongSentencePatterns = function(text) {
  numberPattern = "[-+]?[0-9]+(?:\\.[0-9]+)?(?:[eE][-+]?[0-9]+)?%?"

  text = gsub(
    pattern = paste0(", with values between (", numberPattern, ") and (", numberPattern, ")\\."),
    replacement = ". This estimate could plausibly lie between \\1 and \\2.",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = paste0(", with plausible values between (", numberPattern, ") and (", numberPattern, ")\\."),
    replacement = ". This estimate could plausibly lie between \\1 and \\2.",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = paste0(", with limits from (", numberPattern, ") to (", numberPattern, ")\\."),
    replacement = ". The confidence limits run from \\1 to \\2.",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = paste0(", with limits between (", numberPattern, ") and (", numberPattern, ")\\."),
    replacement = ". The confidence limits run from \\1 to \\2.",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = paste0(", with a 95% confidence interval from (", numberPattern, ") to (", numberPattern, ")\\."),
    replacement = ". The 95% confidence interval runs from \\1 to \\2.",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = paste0(", with a 95% confidence interval between (", numberPattern, ") and (", numberPattern, ")\\."),
    replacement = ". The 95% confidence interval runs from \\1 to \\2.",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = paste0(", with confidence limits from (", numberPattern, ") to (", numberPattern, ")\\."),
    replacement = ". The confidence limits run from \\1 to \\2.",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = paste0(", with confidence limits between (", numberPattern, ") and (", numberPattern, ")\\."),
    replacement = ". The confidence limits run from \\1 to \\2.",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = paste0(", and the 95% confidence interval is (", numberPattern, ") to (", numberPattern, ")\\."),
    replacement = ". The 95% confidence interval runs from \\1 to \\2.",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )
  # Split clauses joined by a semicolon into sentences, starting the new
  # sentence with a capital. A semicolon inside parentheses (such as WMFM's
  # own "from 6 to 20 in these data; for example ...") is left alone.
  text = gsub(
    pattern = ";[[:space:]]+(?![^()]*\\))(\\S)",
    replacement = ". \\U\\1",
    x = text,
    perl = TRUE
  )

  text
}

#' Clean small grammar artefacts created by deterministic rewrites
#'
#' @param text Character vector.
#' @return A character vector with small grammar artefacts cleaned up.
#' @keywords internal
postProcessGrammarCleanup = function(text) {
  text = gsub(
    pattern = "\\b(the expected [[:alpha:]_ .-]+) multiplies by\\b",
    replacement = "\\1 is multiplied by",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = "\\b(the [[:alpha:]_ .-]+) multiplies by\\b",
    replacement = "\\1 is multiplied by",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = "\\bThis means If ([^,.]+?) increases by one unit, is associated with\\b",
    replacement = "This means this is associated with",
    x = text,
    perl = TRUE,
    ignore.case = FALSE
  )

  text = gsub(
    pattern = "\\bThis means if ([^,.]+?) increases by one unit, is associated with\\b",
    replacement = "This means this is associated with",
    x = text,
    perl = TRUE,
    ignore.case = FALSE
  )

  text = gsub(
    pattern = "\\bmeaning If ([^,.]+?) increases by one unit, is associated with\\b",
    replacement = "meaning this is associated with",
    x = text,
    perl = TRUE,
    ignore.case = FALSE
  )

  text = gsub(
    pattern = "\\bmeaning if ([^,.]+?) increases by one unit, is associated with\\b",
    replacement = "meaning this is associated with",
    x = text,
    perl = TRUE,
    ignore.case = FALSE
  )

  text = gsub(
    pattern = "\\bOverall, on average If ([^,.]+?) increases by one unit, in [^,.]+? is associated with\\b",
    replacement = "Overall, on average, each one-unit increase in \\1 is associated with",
    x = text,
    perl = TRUE,
    ignore.case = FALSE
  )

  text = gsub(
    pattern = "\\bOverall, on average if ([^,.]+?) increases by one unit, in [^,.]+? is associated with\\b",
    replacement = "Overall, on average, each one-unit increase in \\1 is associated with",
    x = text,
    perl = TRUE,
    ignore.case = FALSE
  )

  text = gsub(
    pattern = "\\bEach an increase of one unit in ([[:alnum:]_.]+) in ([[:alpha:]_ .-]+?) is associated with\\b",
    replacement = "Each additional \\1 is associated with",
    x = text,
    perl = TRUE,
    ignore.case = FALSE
  )

  text = gsub(
    pattern = "\\bEach an increase of one unit in ([[:alnum:]_.]+) is associated with\\b",
    replacement = "Each additional \\1 is associated with",
    x = text,
    perl = TRUE,
    ignore.case = FALSE
  )

  text = gsub(
    pattern = "\\b([Ff])or each an increase of one unit in (?:mark in )?the test mark\\b",
    replacement = "\\1or each one-point increase in the test mark",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = "\\b([Ff])or each an increase of one unit in ([^,.;:]+)",
    replacement = "\\1or each one-unit increase in \\2",
    x = text,
    perl = TRUE,
    ignore.case = FALSE
  )

  text = gsub(
    pattern = "\\bthe odds is multiplied by\\b",
    replacement = "the odds are multiplied by",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text = gsub(
    pattern = "\\bthe odds is changed by\\b",
    replacement = "the odds are changed by",
    x = text,
    perl = TRUE,
    ignore.case = TRUE
  )

  text
}

#' Normalise whitespace after deterministic post-processing
#'
#' @param text Character vector.
#' @return A character vector with repeated whitespace cleaned up.
#' @keywords internal
postProcessWhitespace = function(text) {
  text = gsub("\\r\\n?", "\\n", text, perl = TRUE)
  text = gsub("[ \t\f\v]+([.,;:!?])", "\\1", text, perl = TRUE)
  text = gsub("([.!?])[ \t\f\v]+([.!?])", "\\1", text, perl = TRUE)
  text = gsub("[ \t\f\v]{2,}", " ", text, perl = TRUE)
  text = gsub("[ \t\f\v]*\\n[ \t\f\v]*", "\n", text, perl = TRUE)
  text = gsub("\\n{3,}", "\n\n", text, perl = TRUE)
  trimws(text)
}

#' Find remaining surface-language issues in explanation text
#'
#' Scans explanation text for recurring surface-language issues that the
#' deterministic post-processing layer is intended to control. This helper is
#' diagnostic only: it does not rewrite the text and it does not make any
#' statistical claims.
#'
#' @param text Character vector of explanation text.
#' @param issueTypes Character vector naming issue groups to scan for. Defaults
#'   to all supported issue groups.
#'
#' @return A data frame with one row per detected issue and columns `element`,
#'   `issueType`, `pattern`, and `matchedText`.
#' @export
findExplanationSurfaceIssues = function(text,
                                         issueTypes = c(
                                           "modelMechanismLanguage",
                                           "unitChangePhrasing",
                                           "verbalFractions",
                                           "confidenceIntervalTerminology",
                                           "longSentencePatterns"
                                         )) {
  if (is.null(text)) {
    return(postProcessIssueDataFrame())
  }

  if (!is.character(text)) {
    stop("`text` must be a character vector or NULL.", call. = FALSE)
  }

  if (!is.character(issueTypes) || length(issueTypes) < 1 || anyNA(issueTypes)) {
    stop("`issueTypes` must be a non-empty character vector.", call. = FALSE)
  }

  rules = postProcessSurfaceIssueRules()
  unknownTypes = setdiff(issueTypes, unique(vapply(rules, `[[`, character(1), "issueType")))

  if (length(unknownTypes) > 0) {
    stop(
      paste0(
        "Unsupported issue type: ",
        paste(unknownTypes, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  rules = rules[vapply(
    rules,
    function(rule) {
      rule$issueType %in% issueTypes
    },
    logical(1)
  )]

  rows = list()

  for (i in seq_along(text)) {
    textElement = text[[i]]

    if (is.na(textElement)) {
      next
    }

    for (rule in rules) {
      matches = gregexpr(
        pattern = rule$pattern,
        text = textElement,
        perl = TRUE,
        ignore.case = TRUE
      )
      matchedText = regmatches(textElement, matches)[[1]]

      if (length(matchedText) == 1 && identical(matchedText, character(0))) {
        next
      }

      for (match in unique(matchedText)) {
        rows[[length(rows) + 1]] = data.frame(
          element = i,
          issueType = rule$issueType,
          pattern = rule$name,
          matchedText = match,
          stringsAsFactors = FALSE
        )
      }
    }
  }

  if (length(rows) == 0) {
    return(postProcessIssueDataFrame())
  }

  do.call(rbind, rows)
}

#' Create an empty surface issue data frame
#'
#' @return An empty data frame using the surface issue schema.
#' @keywords internal
postProcessIssueDataFrame = function() {
  data.frame(
    element = integer(0),
    issueType = character(0),
    pattern = character(0),
    matchedText = character(0),
    stringsAsFactors = FALSE
  )
}

#' Surface issue scan rules
#'
#' @return A list of diagnostic surface issue rules.
#' @keywords internal
postProcessSurfaceIssueRules = function() {
  list(
    list(
      issueType = "modelMechanismLanguage",
      name = "technicalModelTerms",
      pattern = paste0(
        "\\b(?:linear model|regression model|fitted model|interaction term|",
        "coefficient|intercept|slope|parameter)\\b"
      )
    ),
    list(
      issueType = "unitChangePhrasing",
      name = "oneNamedUnitChange",
      pattern = "\\bone-[[:alnum:]_.-]+ (?:rise|increase)\\b"
    ),
    list(
      issueType = "unitChangePhrasing",
      name = "oneUnitChange",
      pattern = "\\bone-unit (?:rise|increase) in [[:alnum:]_.]+\\b"
    ),
    list(
      issueType = "verbalFractions",
      name = "verbalFraction",
      pattern = paste0(
        "\\b(?:one-third|two-thirds|three-quarters|one-quarter|",
        "a quarter|one-fifth|a fifth|four-fifths|one half|one-half|a half)\\b"
      )
    ),
    list(
      issueType = "confidenceIntervalTerminology",
      name = "multiplicativeConfidenceInterval",
      pattern = paste0(
        "\\b(?:multiplicative confidence intervals?|",
        "multiplicative confidence limits?|multiplicative intervals?)\\b"
      )
    ),
    list(
      issueType = "longSentencePatterns",
      name = "embeddedConfidenceRange",
      pattern = paste0(
        ", with (?:plausible values|values|limits|confidence limits|",
        "a 95% confidence interval) (?:between|from) [^.]+"
      )
    )
  )
}

#' Diagnose deterministic explanation surface processing
#'
#' Runs the deterministic explanation surface processor in debug mode and
#' records surface-language issues before and after processing. This helper is
#' intended for developer review and tests. It does not change the explanation
#' pipeline and it does not make statistical claims.
#'
#' @param text Character vector of explanation text.
#' @param audit Optional explanation audit object passed to
#'   `postProcessExplanationText()`.
#'
#' @return A list with original text, processed text, applied rule names,
#'   detected issues before processing, detected issues after processing, and
#'   the number of unresolved issues.
#' @export
#'
#' @examples
#' diagnoseExplanationSurfaceProcessing(
#'   "A one-unit rise multiplies the expected count by 0.21."
#' )
diagnoseExplanationSurfaceProcessing = function(text, audit = NULL) {
  if (is.null(text)) {
    processed = postProcessExplanationText(text, audit = audit, debug = TRUE)
    out = list(
      original = processed$original,
      processed = processed$processed,
      rulesApplied = processed$rulesApplied,
      issuesBefore = postProcessIssueDataFrame(),
      issuesAfter = postProcessIssueDataFrame(),
      unresolvedIssueCount = 0L
    )
    class(out) = "wmfmExplanationSurfaceDiagnosis"
    return(out)
  }

  if (!is.character(text)) {
    stop("`text` must be a character vector or NULL.", call. = FALSE)
  }

  processed = postProcessExplanationText(text, audit = audit, debug = TRUE)
  issuesBefore = findExplanationSurfaceIssues(processed$original)
  issuesAfter = findExplanationSurfaceIssues(processed$processed)

  out = list(
    original = processed$original,
    processed = processed$processed,
    rulesApplied = processed$rulesApplied,
    issuesBefore = issuesBefore,
    issuesAfter = issuesAfter,
    unresolvedIssueCount = nrow(issuesAfter)
  )
  class(out) = "wmfmExplanationSurfaceDiagnosis"
  out
}

#' Print an explanation surface diagnosis
#'
#' @param x A `wmfmExplanationSurfaceDiagnosis` object.
#' @param ... Additional arguments, currently unused.
#'
#' @return The input object, invisibly.
#' @export
print.wmfmExplanationSurfaceDiagnosis = function(x, ...) {
  cat("Explanation surface diagnosis\n")
  cat("Rules applied:", length(x$rulesApplied), "\n")

  if (length(x$rulesApplied) > 0) {
    cat("- ", paste(x$rulesApplied, collapse = "\n- "), "\n", sep = "")
  }

  cat("Issues before processing:", nrow(x$issuesBefore), "\n")
  cat("Issues after processing:", nrow(x$issuesAfter), "\n")

  invisible(x)
}
