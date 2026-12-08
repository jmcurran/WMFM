
#' Determine whether a research question already has a complete specialised response
#'
#' @param model Fitted model object.
#'
#' @return Logical scalar.
#' @keywords internal
#' @noRd
isSpecialisedResearchQuestionResponse = function(model) {
  objective = attr(model, "wmfm_research_question_objective", exact = TRUE)
  if (!inherits(objective, "wmfmQuestionObjective")) {
    return(FALSE)
  }

  # A causal question gets the ordinary explanation (plus a note), so it is
  # not a specialised response.
  if (isCausalResearchQuestion(model)) {
    return(FALSE)
  }

  if (isTRUE(objective$requiresFollowup) ||
      objective$route %in% c(
        "needs_input",
        "needs_clarification",
        "alternative_analysis_needed",
        "out_of_scope"
      )) {
    return(TRUE)
  }

  identical(objective$route, "model_answer") &&
    objective$archetype %in% c(
      "individual_prediction",
      "expected_response",
      "compare_groups_or_profiles"
    )
}

#' Build a question-aware prompt contract
#'
#' @param model Fitted model object.
#'
#' @return Character scalar prompt block.
#' @keywords internal
#' @noRd
buildQuestionAwareExplanationPromptBlock = function(model) {
  objective = attr(model, "wmfm_research_question_objective", exact = TRUE)
  if (!inherits(objective, "wmfmQuestionObjective")) {
    return("")
  }

  if (isCausalResearchQuestion(model)) {
    return(paste(
      "Question-aware explanation contract:",
      "The student asks whether a predictor causes a change in the response.",
      "Write the full explanation of the model as usual: what is being modelled, the estimated effects with their confidence intervals, and how much variation the model explains if R-squared is shown.",
      "Describe the effects as associations. Do not say that a predictor causes, drives or leads to a change in the response, and do not say that it cannot.",
      "WMFM adds a note after your explanation on what a causal conclusion would need, so do not write one yourself.",
      sep = "\n"
    ))
  }

  if (identical(objective$archetype, "individual_prediction")) {
    prediction = objective$predictionPayload$predictionResult %||% list()
    assumedValuesInstruction = buildAssumedPredictorValuesInstruction(prediction)
    if (!identical(prediction$status, "ok")) {
      missingText = paste(objective$unsupportedOrMissing %||% character(0), collapse = ", ")
      return(paste(
        "Question-aware explanation contract:",
        "Write the full explanation of the model first: what is being modelled, the estimated effects with their confidence intervals, and how much variation the model explains if R-squared is shown.",
        paste0("A specific prediction needs values for: ", missingText, ". WMFM adds a note saying so after your explanation, so do not ask for these values yourself."),
        "Do not invent predictor values or give a numerical prediction.",
        sep = "\n"
      ))
    }

    if (identical(prediction$modelType, "glm") && identical(prediction$responseDescription, "probability")) {
      return(paste(
        "Question-aware explanation contract:",
        "Primary task: explain the model, then answer the student's individual-outcome question with the fitted probability.",
        "Write the full explanation of the model first: what is being modelled, the estimated effects with their confidence intervals, and how much variation the model explains if R-squared is shown.",
        "Then answer the student's question in a final paragraph using the fitted probability below.",
        assumedValuesInstruction,
        paste0("Resolved predictor profile: ", formatFollowupPredictorSettings(prediction$resolvedPredictorValues)),
        paste0("Deterministic fitted probability: ", formatFollowupPredictionNumber(prediction$fittedPrediction)),
        "An individual future outcome is binary; do not invent or imply a continuous prediction interval.",
        "Do not convert the probability into a pass/fail or yes/no classification unless the question supplies an explicit threshold.",
        "Do not recompute, replace, contradict, or relabel the deterministic probability.",
        sep = "\n"
      ))
    }

    if (identical(prediction$modelType, "glm") && identical(prediction$responseDescription, "expected_count")) {
      futureText = if (is.list(prediction$predictionInterval)) {
        paste0(
          "Deterministic conditional 95% future-count interval: ",
          formatFollowupPredictionNumber(prediction$predictionInterval$lwr), " to ",
          formatFollowupPredictionNumber(prediction$predictionInterval$upr),
          ". This interval conditions on the fitted mean and does not include parameter uncertainty."
        )
      } else {
        "No future-count interval has been supplied; do not invent one."
      }
      return(paste(
        "Question-aware explanation contract:",
        "Primary task: explain the model, then answer the student's future-count question with the fitted expected count.",
        "Write the full explanation of the model first: what is being modelled, the estimated effects with their confidence intervals, and how much variation the model explains if R-squared is shown.",
        "Then answer the student's question in a final paragraph using the expected count below.",
        assumedValuesInstruction,
        paste0("Resolved predictor profile: ", formatFollowupPredictorSettings(prediction$resolvedPredictorValues)),
        paste0("Deterministic expected count: ", formatFollowupPredictionNumber(prediction$fittedPrediction)),
        futureText,
        "An expected count is not the exact count that will occur.",
        "Do not recompute, replace, contradict, or relabel the deterministic quantities.",
        sep = "\n"
      ))
    }

    intervalText = if (is.list(prediction$predictionInterval)) {
      paste0(formatFollowupPredictionNumber(prediction$predictionInterval$lwr), " to ", formatFollowupPredictionNumber(prediction$predictionInterval$upr))
    } else {
      "not supplied"
    }
    return(paste(
      "Question-aware explanation contract:",
      "Primary task: explain the model, then answer the student's individual-prediction research question.",
      "Write the full explanation of the model first: what is being modelled, the estimated effects with their confidence intervals, and how much variation the model explains if R-squared is shown.",
      "Then answer the student's question in a final paragraph: give the predicted value and the 95% prediction interval below, and say in practical terms how wide the interval is and what that means for this individual.",
      assumedValuesInstruction,
      paste0("Resolved predictor profile: ", formatFollowupPredictorSettings(prediction$resolvedPredictorValues)),
      paste0("Deterministic fitted prediction: ", formatFollowupPredictionNumber(prediction$fittedPrediction)),
      paste0("Deterministic 95% individual prediction interval: ", intervalText),
      "Do not recompute, replace, contradict, or relabel these quantities.",
      sep = "\n"
    ))
  }

  if (identical(objective$archetype, "expected_response")) {
    prediction = objective$answerPayload$predictionResult %||% list()
    if (!identical(prediction$status, "ok")) {
      return(paste(
        "Question-aware explanation contract:",
        "Primary task: explain what information is missing for the expected-response estimate.",
        "Write the full explanation of the model first: what is being modelled, the estimated effects with their confidence intervals, and how much variation the model explains if R-squared is shown.",
        "WMFM adds a note on the missing values after your explanation. Do not substitute an average profile or invent values.",
        sep = "\n"
      ))
    }
    familyInstruction = if (identical(prediction$responseDescription, "probability")) {
      "Interpret this as a fitted probability. Do not present it as a guaranteed individual outcome or apply a classification threshold unless one is explicitly supplied."
    } else if (identical(prediction$responseDescription, "expected_count")) {
      "Interpret this as an expected count. Do not claim that it is the exact future count."
    } else {
      "Interpret this as an expected or average response."
    }
    quantityLabel = if (identical(prediction$responseDescription, "probability")) {
      "Deterministic fitted probability: "
    } else if (identical(prediction$responseDescription, "expected_count")) {
      "Deterministic expected count: "
    } else {
      "Deterministic expected response: "
    }
    return(paste(
      "Question-aware explanation contract:",
      "Primary task: explain the model, then answer the expected or average response question.",
      "Write the full explanation of the model first: what is being modelled, the estimated effects with their confidence intervals, and how much variation the model explains if R-squared is shown.",
      "Then answer the question in a final paragraph using the expected response below.",
      buildAssumedPredictorValuesInstruction(prediction),
      paste0("Resolved predictor profile: ", formatFollowupPredictorSettings(prediction$resolvedPredictorValues)),
      paste0(quantityLabel, formatFollowupPredictionNumber(prediction$fittedPrediction)),
      "Use the supplied confidence interval for the fitted mean, probability, or expected count when available.",
      familyInstruction,
      "Do not call this an individual prediction and do not describe its confidence interval as a prediction interval.",
      "Keep general coefficient interpretation secondary.",
      sep = "\n"
    ))
  }

  if (identical(objective$archetype, "compare_groups_or_profiles")) {
    comparison = objective$answerPayload %||% list()
    if (!identical(comparison$status, "ok")) {
      return(paste(
        "Question-aware explanation contract:",
        "Write the full explanation of the model first: what is being modelled, the estimated effects with their confidence intervals, and how much variation the model explains if R-squared is shown.",
        "WMFM adds a note on the missing values after your explanation. Do not invent omitted predictor values.",
        sep = "\n"
      ))
    }
    familyInstruction = if (identical(comparison$responseDescription, "probability")) {
      "Compare fitted probabilities on the response scale; do not turn them into guaranteed individual outcomes."
    } else if (identical(comparison$responseDescription, "expected_count")) {
      "Compare expected counts on the response scale; do not describe either expected count as an exact future count."
    } else {
      "Compare fitted mean responses on the response scale."
    }
    return(paste(
      "Question-aware explanation contract:",
      "Primary task: compare the two expected responses directly.",
      paste0("First profile: ", formatFollowupPredictorSettings(comparison$leftProfile)),
      paste0("Second profile: ", formatFollowupPredictorSettings(comparison$rightProfile)),
      paste0("Deterministic second-minus-first difference: ", formatFollowupPredictionNumber(comparison$difference)),
      familyInstruction,
      "Interpret the supplied confidence interval as uncertainty in the expected-response difference.",
      "Do not relabel it as an individual prediction interval.",
      "In the explanation, say how much higher or lower the second setting is than the first; do not write a signed second-minus-first difference.",
      sep = "\n"
    ))
  }

  ""
}


#' Ask, in plain words, what counts as a pass or a success
#'
#' Used when a question asks whether an outcome will pass, fail or succeed
#' without saying where the cutoff is. The request names the model's own
#' response, gives its range in the data, and suggests a wording with a round
#' value near the median, so the example suits any data set.
#'
#' @param model Fitted model object.
#'
#' @return Character scalar, or `""` when the response is not a plain numeric
#'   column.
#' @keywords internal
#' @noRd
buildOutcomeThresholdRequest = function(model) {
  frame = tryCatch(stats::model.frame(model), error = function(e) NULL)
  if (is.null(frame) || ncol(frame) < 1L) {
    return("")
  }

  responseName = names(frame)[[1]]
  response = frame[[1]]
  if (!is.numeric(response) || !is.null(dim(response)) ||
      !identical(make.names(responseName), responseName)) {
    return("")
  }

  response = response[is.finite(response)]
  if (!length(response)) {
    return("")
  }

  example = formatFollowupPredictionNumber(signif(stats::median(response), 2))
  paste0(
    "To say whether this counts as a pass or a success, WMFM needs the rule in your own words, ",
    "for example \"pass means ", responseName, " is at least ", example, "\" (",
    responseName, " ranges from ", formatFollowupPredictionNumber(min(response)),
    " to ", formatFollowupPredictionNumber(max(response)), " in these data). ",
    "WMFM does not choose a cutoff for you."
  )
}

#' Ask, in plain words, for the predictor values a prediction needs
#'
#' Each numeric predictor is described with its range in the data and an
#' example phrase the question parser understands; each factor with its
#' groups. The request does not use `name = value` notation.
#'
#' @param model Fitted model object.
#' @param missingPredictors Character vector of predictor names.
#'
#' @return Character scalar.
#' @keywords internal
#' @noRd
buildMissingPredictorRequest = function(model, missingPredictors) {
  mf = stats::model.frame(model)

  descriptions = vapply(
    missingPredictors,
    function(name) {
      column = mf[[name]]
      levels = if (is.factor(column)) levels(column) else model$xlevels[[name]]
      if (length(levels) > 0L) {
        return(paste0(name, " (", formatChoiceList(levels, "or"), ")"))
      }
      values = suppressWarnings(as.numeric(column))
      values = values[is.finite(values)]
      if (!length(values)) {
        return(name)
      }
      example = format(signif(stats::median(values), 2), trim = TRUE)
      paste0(
        name, " (from ", format(signif(min(values), 3), trim = TRUE), " to ",
        format(signif(max(values), 3), trim = TRUE), " in these data; for example, \"",
        tolower(name), " of ", example, "\")"
      )
    },
    character(1)
  )

  paste0(
    "To give a specific prediction, WMFM needs ",
    if (length(missingPredictors) == 1L) "one more detail" else "more details",
    " in your question. Add ",
    formatChoiceList(descriptions, "and"),
    " in your own words. WMFM does not fill in missing values for you."
  )
}

#' Join items as "a", "a and b" or "a, b, and c"
#'
#' @keywords internal
#' @noRd
formatChoiceList = function(items, conjunction = "and") {
  items = as.character(items)
  if (length(items) <= 1L) {
    return(paste(items, collapse = ""))
  }
  if (length(items) == 2L) {
    return(paste(items, collapse = paste0(" ", conjunction, " ")))
  }
  paste0(paste(items[-length(items)], collapse = ", "), ", ", conjunction, " ", items[[length(items)]])
}

#' Build a deterministic research-question clarification
#'
#' @param objective A `wmfmQuestionObjective` object.
#' @param model Fitted model object.
#'
#' @return Character scalar clarification or capability response.
#' @keywords internal
#' @noRd
buildDeterministicResearchQuestionClarification = function(objective, model) {
  route = attr(model, "wmfm_research_question_route", exact = TRUE)
  routeResponse = trimws(as.character(route$deterministicResponse %||% ""))

  # Only a question that needs more input should be asked for predictor
  # values. Other routes (a causal question, a diagnostic question, a
  # threshold probability, the purpose of the analysis) name no predictor
  # values by their nature, so the missing-value check below would wrongly
  # answer them with a request for values.
  routeName = objective$route %||% route$route %||% ""
  if (!routeName %in% c("needs_input", "needs_clarification")) {
    if (identical(route$reason %||% "", "causal_claim_not_supported")) {
      return(buildCausalQuestionQualification(model))
    }
    if (nzchar(routeResponse)) {
      return(routeResponse)
    }
    return("I need a more specific research question before I can determine what the fitted model should answer.")
  }

  missing = unique(trimws(as.character(objective$unsupportedOrMissing %||% character(0))))
  missing = missing[nzchar(missing)]
  predictorNames = names(stats::model.frame(model))[-1]

  profile = objective$profile %||% list()
  suppliedPredictors = names(profile)
  if (length(suppliedPredictors) > 0L) {
    suppliedPredictors = suppliedPredictors[vapply(
      profile,
      function(value) {
        !is.null(value) && length(value) > 0L && !all(is.na(value)) &&
          any(nzchar(trimws(as.character(value))))
      },
      logical(1)
    )]
  }
  missingFromProfile = setdiff(predictorNames, suppliedPredictors)
  declaredMissingPredictors = intersect(missing, predictorNames)
  missingPredictors = predictorNames[predictorNames %in% unique(c(
    declaredMissingPredictors,
    missingFromProfile
  ))]

  if (length(missingPredictors) > 0L) {
    return(buildMissingPredictorRequest(model, missingPredictors))
  }

  if (identical(objective$reason, "missing_outcome_threshold")) {
    thresholdRequest = buildOutcomeThresholdRequest(model)
    if (nzchar(thresholdRequest)) {
      return(thresholdRequest)
    }
  }

  if (nzchar(routeResponse)) {
    return(routeResponse)
  }

  "I need a more specific research question before I can determine what the fitted model should answer."
}

#' Is the research question a causal question?
#'
#' @param model Fitted model object.
#'
#' @return Logical scalar.
#' @keywords internal
#' @noRd
isCausalResearchQuestion = function(model) {
  route = attr(model, "wmfm_research_question_route", exact = TRUE)
  inherits(route, "wmfmQuestionRoute") &&
    identical(route$reason %||% "", "causal_claim_not_supported")
}

#' Explain what a causal research question needs
#'
#' Added after the model explanation when the research question asks whether
#' a predictor causes a change in the response. It explains why the fitted
#' association is not by itself evidence of cause and effect: that depends on
#' how the data were collected (whether the predictor was assigned at random),
#' not on the regression model. It does not claim that regression can never
#' support a causal conclusion.
#'
#' @param model Fitted model object.
#'
#' @return Character scalar.
#' @keywords internal
#' @noRd
buildCausalQuestionQualification = function(model) {
  frame = tryCatch(stats::model.frame(model), error = function(e) NULL)
  responseName = if (is.null(frame)) "the response" else names(frame)[1]
  predictorNames = if (is.null(frame)) character(0) else names(frame)[-1]

  route = attr(model, "wmfm_research_question_route", exact = TRUE)
  questionText = tolower(as.character(route$originalText %||% attr(model, "wmfm_research_question", exact = TRUE) %||% ""))
  named = predictorNames[vapply(
    predictorNames,
    function(name) nchar(name) >= 3L && grepl(tolower(name), questionText, fixed = TRUE),
    logical(1)
  )]

  if (length(named) > 0L) {
    predictorText = formatChoiceList(named, "and")
    verb = if (length(named) == 1L) "was" else "were"
  } else {
    predictorText = "the predictor values"
    verb = "were"
  }

  paste0(
    "Whether this shows cause and effect depends on how the data were collected, not on the model. ",
    "If ", predictorText, " ", verb, " assigned at random, as in a designed experiment, ",
    "a difference in ", responseName, " could be attributed to ", predictorText, ". ",
    "If ", predictorText, " ", verb, " only observed, the groups being compared may also differ in other ways that affect ",
    responseName, ", so these results show an association, not that changing ", predictorText,
    " would change ", responseName, "."
  )
}

#' Research-question routes that get the full model explanation
#'
#' Questions on these routes get the language-model explanation. A question
#' that needs more input or clarification still gets the explanation, followed
#' by a note on what to supply. Other routes (out of scope, alternative
#' analysis, analysis purpose, statistical education) get only their
#' deterministic response.
#'
#' @return Character vector of route names.
#' @keywords internal
#' @noRd
researchQuestionRoutesWithFullExplanation = function() {
  c("model_answer", "explanation_preference", "needs_input", "needs_clarification")
}

#' Add the deterministic research-question answer to an explanation
#'
#' The language model writes the full explanation and is given the
#' deterministic answer to include. If its text does not contain the
#' deterministic fitted value, the deterministic answer is added at the end so
#' the student always sees the verified result. When the question still needs
#' predictor values, a note saying which ones is added at the end.
#'
#' @param explanation Character scalar language-model explanation.
#' @param model Fitted model object.
#'
#' @return Character scalar explanation.
#' @keywords internal
#' @noRd
addDeterministicResearchQuestionAnswer = function(explanation, model) {
  objective = attr(model, "wmfm_research_question_objective", exact = TRUE)
  if (!inherits(objective, "wmfmQuestionObjective")) {
    return(explanation)
  }

  explanation = trimws(as.character(explanation %||% ""))
  answer = ""
  requirements = list()

  if (objective$archetype %in% c("individual_prediction", "expected_response")) {
    payload = if (identical(objective$archetype, "expected_response")) objective$answerPayload else objective$predictionPayload
    prediction = payload$predictionResult %||% list()
    if (is.list(payload) && identical(prediction$status, "ok")) {
      modelCopy = model
      attr(modelCopy, "wmfm_model_followup_payload") = payload
      answer = buildDeterministicFollowupAnswer(model = modelCopy)
      answer = sub("^For the follow-up question, ", "For the research question, ", answer)
      answer = joinExplanationSentences(answer, describeAssumedPredictorValues(prediction))
      # An individual prediction is answered by its prediction interval (the
      # confidence interval for the mean is optional); an expected response,
      # or a prediction without a prediction interval, by its confidence
      # interval.
      hasPredictionInterval = is.list(prediction$predictionInterval)
      requirements = list(list(
        estimate = prediction$fittedPrediction,
        confidence = prediction$confidenceInterval,
        prediction = prediction$predictionInterval,
        required = if (identical(objective$archetype, "individual_prediction") && hasPredictionInterval) {
          "prediction"
        } else {
          "confidence"
        }
      ))
      threshold = suppressWarnings(as.numeric(objective$outcomeThreshold %||% NA_real_))
      if (length(threshold) == 1L && is.finite(threshold) &&
          is.numeric(prediction$fittedPrediction) && length(prediction$fittedPrediction) == 1L) {
        direction = if (prediction$fittedPrediction >= threshold) "above" else "below"
        answer = paste0(
          answer,
          " The fitted expected value is ", direction,
          " the supplied threshold of ", formatFollowupPredictionNumber(threshold),
          ". The individual prediction interval should be used to judge how uncertain an individual outcome remains."
        )
      }
    }
  } else if (identical(objective$archetype, "compare_groups_or_profiles")) {
    comparison = objective$answerPayload
    answer = buildDeterministicResearchQuestionComparisonAnswer(comparison, model)
    requirements = list(
      list(estimate = comparison$leftExpectedResponse),
      list(estimate = comparison$rightExpectedResponse),
      list(estimate = comparison$difference, confidence = comparison$confidenceInterval)
    )
  }

  if (nzchar(answer)) {
    # The answer is the estimate together with its interval: drop any sentence
    # that gives the estimate a different interval, and add WMFM's answer
    # unless every estimate and interval is already stated.
    explanation = removeIncorrectResearchAnswerIntervalSentences(explanation, requirements)
    if (!explanationStatesResearchAnswer(explanation, requirements)) {
      explanation = joinExplanationParagraphs(explanation, answer)
    }
    # A prediction can be computed while the question still needs something
    # else, such as what "pass" means; ask for it after the answer.
    if ((objective$route %||% "") %in% c("needs_input", "needs_clarification")) {
      clarification = buildDeterministicResearchQuestionClarification(
        objective = objective,
        model = model
      )
      explanation = joinExplanationParagraphs(explanation, clarification)
    }
    if (isCausalResearchQuestion(model)) {
      explanation = joinExplanationParagraphs(explanation, buildCausalQuestionQualification(model))
    }
    return(explanation)
  }

  if (isCausalResearchQuestion(model)) {
    return(joinExplanationParagraphs(explanation, buildCausalQuestionQualification(model)))
  }

  if (isTRUE(objective$requiresFollowup)) {
    clarification = buildDeterministicResearchQuestionClarification(
      objective = objective,
      model = model
    )
    return(joinExplanationParagraphs(explanation, clarification))
  }

  explanation
}

#' Find the numbers in a sentence that agree with a value
#'
#' A written number agrees with `value` when it equals the absolute value
#' rounded to the decimals written, allowing for rounding twice, so "65" and
#' "64.8" both agree with 64.81.
#' A whole number with one significant digit agrees only when it is exactly
#' the value, so small integers in ordinary prose are not mistaken for it.
#' Probabilities may also be written as percentages. With `strict = TRUE` a
#' whole number needs three significant digits.
#'
#' @param text Character scalar.
#' @param value Numeric scalar.
#' @param strict Logical scalar.
#'
#' @return Logical vector, one element per number written in `text`.
#' @keywords internal
#' @noRd
researchAnswerNumberMatches = function(text, value, strict = FALSE) {
  tokens = regmatches(
    text,
    gregexpr("(?<![0-9.])-?[0-9]+(?:\\.[0-9]+)?(?![0-9])%?", text, perl = TRUE)
  )[[1]]
  value = suppressWarnings(as.numeric(value))
  if (!length(tokens) || length(value) != 1L || !is.finite(value)) {
    return(rep(FALSE, length(tokens)))
  }

  vapply(tokens, function(token) {
    isPercent = endsWith(token, "%")
    number = sub("%$", "", token)
    target = abs(value)
    if (isPercent) {
      if (target > 1) {
        return(FALSE)
      }
      target = 100 * target
    }
    decimals = if (grepl(".", number, fixed = TRUE)) nchar(sub("^[^.]*\\.", "", number)) else 0L
    significant = gsub("[^0-9]", "", sub("^-?[0.]*", "", number))
    minimumDigits = if (isTRUE(strict)) 3L else 2L
    if (decimals == 0L && nchar(significant) < minimumDigits && abs(target - abs(as.numeric(number))) > 1e-9) {
      return(FALSE)
    }
    # Allow for rounding twice (44.546 -> 44.55 in the prompt -> 44.6).
    abs(target - abs(as.numeric(number))) <= 0.55 * 10^(-decimals) + 1e-9
  }, logical(1), USE.NAMES = FALSE)
}

#' Split explanation text into sentences
#'
#' @param explanation Character scalar.
#'
#' @return Character vector.
#' @keywords internal
#' @noRd
splitResearchAnswerSentences = function(explanation) {
  text = trimws(as.character(explanation %||% ""))
  if (!nzchar(text)) {
    return(character())
  }
  # Split after a full stop that is not a decimal point.
  strsplit(text, "(?<=[.!?])(?![0-9])\\s*", perl = TRUE)[[1]]
}

#' Check that a sentence states an interval of the right type
#'
#' @param sentence Character scalar.
#' @param interval List with `lwr` and `upr`, or `NULL`.
#' @param type `"confidence"` or `"prediction"`.
#'
#' @return Logical scalar.
#' @keywords internal
#' @noRd
sentenceStatesResearchAnswerInterval = function(sentence, interval, type) {
  if (!is.list(interval)) {
    return(FALSE)
  }
  bounds = suppressWarnings(as.numeric(c(interval$lwr, interval$upr)))
  if (length(bounds) != 2L || !all(is.finite(bounds))) {
    return(FALSE)
  }
  if (!all(vapply(bounds, function(bound) any(researchAnswerNumberMatches(sentence, bound)), logical(1)))) {
    return(FALSE)
  }

  mentionsPrediction = grepl("prediction interval|individual", sentence, ignore.case = TRUE)
  if (identical(type, "prediction")) {
    mentionsPrediction
  } else {
    !grepl("prediction interval", sentence, ignore.case = TRUE)
  }
}

#' Check that an explanation states every part of the research answer
#'
#' Each requirement is an estimate with, optionally, a confidence interval
#' and a prediction interval, and `required`, the interval types that must be
#' stated (by default, those present). The estimate must appear, and each
#' required interval must be given in one sentence with both bounds and the
#' right interval type.
#'
#' @param explanation Character scalar.
#' @param requirements List of requirements.
#'
#' @return Logical scalar.
#' @keywords internal
#' @noRd
explanationStatesResearchAnswer = function(explanation, requirements) {
  if (!length(requirements)) {
    return(FALSE)
  }
  sentences = splitResearchAnswerSentences(explanation)

  all(vapply(requirements, function(requirement) {
    estimateStated = any(vapply(sentences, function(sentence) {
      any(researchAnswerNumberMatches(sentence, requirement$estimate))
    }, logical(1)))
    if (!estimateStated) {
      return(FALSE)
    }
    required = requirement$required %||% c("confidence", "prediction")
    for (type in required) {
      interval = requirement[[type]]
      if (is.list(interval) &&
          !any(vapply(sentences, sentenceStatesResearchAnswerInterval, logical(1), interval = interval, type = type))) {
        return(FALSE)
      }
    }
    TRUE
  }, logical(1)))
}

#' Remove sentences that give a research-answer estimate the wrong interval
#'
#' A sentence is removed when it states one of the answer's estimates that has
#' an interval (to a precision that cannot be a coincidence), refers to an
#' interval, gives two other numbers, and does not correctly state any of that
#' estimate's intervals. This catches wrong bounds and an interval of
#' the wrong type (for example a prediction interval for a mean). Sentences
#' that do not state an answer estimate are left alone.
#'
#' @param explanation Character scalar.
#' @param requirements List of requirements, as for
#'   `explanationStatesResearchAnswer()`.
#'
#' @return Character scalar.
#' @keywords internal
#' @noRd
removeIncorrectResearchAnswerIntervalSentences = function(explanation, requirements) {
  text = trimws(as.character(explanation %||% ""))
  if (!nzchar(text) || !length(requirements)) {
    return(text)
  }

  paragraphs = strsplit(text, "\n\\s*\n", perl = TRUE)[[1]]
  paragraphs = vapply(paragraphs, function(paragraph) {
    sentences = splitResearchAnswerSentences(paragraph)
    keep = vapply(sentences, function(sentence) {
      if (!grepl("interval|between|from\\s.*\\sto\\s", sentence, ignore.case = TRUE, perl = TRUE)) {
        return(TRUE)
      }
      for (requirement in requirements) {
        intervals = Filter(is.list, list(
          confidence = requirement$confidence,
          prediction = requirement$prediction
        ))
        if (!length(intervals)) {
          next
        }
        matches = researchAnswerNumberMatches(sentence, requirement$estimate, strict = TRUE)
        if (!any(matches) || sum(!matches) < 2L) {
          next
        }
        statesOne = any(vapply(names(intervals), function(type) {
          sentenceStatesResearchAnswerInterval(sentence, intervals[[type]], type)
        }, logical(1)))
        if (!statesOne) {
          return(FALSE)
        }
      }
      TRUE
    }, logical(1))
    trimws(paste(sentences[keep], collapse = " "))
  }, character(1), USE.NAMES = FALSE)

  paste(paragraphs[nzchar(paragraphs)], collapse = "\n\n")
}

#' Describe assumed predictor values as student-facing sentences
#'
#' @param prediction A prediction result list.
#'
#' @return Character scalar; empty when nothing was assumed.
#' @keywords internal
#' @noRd
describeAssumedPredictorValues = function(prediction) {
  assumed = prediction$assumedPredictorValues %||% list()
  explanations = vapply(assumed, function(entry) entry$explanation %||% "", character(1))
  explanations = explanations[nzchar(explanations)]
  if (!length(explanations)) {
    return("")
  }
  sentences = paste0(toupper(substring(explanations, 1, 1)), substring(explanations, 2), ".")
  paste(sentences, collapse = " ")
}

#' Join sentences with a space, skipping empty ones
#'
#' @keywords internal
#' @noRd
joinExplanationSentences = function(...) {
  parts = trimws(as.character(c(...)))
  paste(parts[nzchar(parts)], collapse = " ")
}

#' Join explanation paragraphs, skipping empty ones
#'
#' @keywords internal
#' @noRd
joinExplanationParagraphs = function(...) {
  parts = trimws(as.character(c(...)))
  paste(parts[nzchar(parts)], collapse = "\n\n")
}

#' Tell the language model which predictor values were assumed
#'
#' @param prediction A prediction result list.
#'
#' @return Character scalar instruction; empty when nothing was assumed.
#' @keywords internal
#' @noRd
buildAssumedPredictorValuesInstruction = function(prediction) {
  assumed = prediction$assumedPredictorValues %||% list()
  if (!length(assumed)) {
    return("")
  }

  descriptions = vapply(assumed, function(entry) entry$explanation %||% "", character(1))
  descriptions = descriptions[nzchar(descriptions)]
  if (!length(descriptions)) {
    return("")
  }

  paste0(
    "Assumed values: ", paste(descriptions, collapse = "; "), ". ",
    "State this assumption plainly when you give the prediction."
  )
}
