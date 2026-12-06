#' List WMFM evaluation examples
#'
#' @param package Character. Package containing the examples.
#' @param includeTestExamples Logical. Include developer and test examples.
#'
#' @return A data frame containing stable example numbers, names, and evaluation metadata.
#' @export
listWMFMEvaluationExamples = function(package = "WMFM", includeTestExamples = FALSE) {
  publicDetails = listWMFMExampleDetails(
    package = package,
    includeTestExamples = FALSE
  )

  details = publicDetails

  if (isTRUE(includeTestExamples)) {
    details = listWMFMExampleDetails(
      package = package,
      includeTestExamples = TRUE
    )
  } else {
    allDetails = listWMFMExampleDetails(
      package = package,
      includeTestExamples = TRUE
    )
    additionalDetails = allDetails[
      !allDetails$examplePath %in% publicDetails$examplePath,
      ,
      drop = FALSE
    ]

    if (nrow(additionalDetails) > 0) {
      hasEvaluationMetadata = vapply(
        seq_len(nrow(additionalDetails)),
        function(i) {
          evaluation = readWMFMEvaluationMetadata(
            exampleRecord = additionalDetails[i, , drop = FALSE],
            package = package
          )
          evaluationFields = c(
            evaluation$datasetGroup %||% "",
            evaluation$taskType %||% "",
            evaluation$intendedIntent %||% "",
            evaluation$suite %||% "",
            evaluation$expectedArchetype %||% "",
            evaluation$expectedRoute %||% ""
          )
          any(nzchar(trimws(as.character(evaluationFields))))
        },
        logical(1)
      )
      additionalDetails = additionalDetails[
        hasEvaluationMetadata,
        ,
        drop = FALSE
      ]
      details = rbind(publicDetails, additionalDetails)
    }
  }

  records = lapply(seq_len(nrow(details)), function(i) {
    evaluation = readWMFMEvaluationMetadata(
      exampleRecord = details[i, , drop = FALSE],
      package = package
    )
    data.frame(
      number = i,
      name = details$exampleName[[i]],
      datasetGroup = as.character(evaluation$datasetGroup %||% ""),
      taskType = as.character(evaluation$taskType %||% ""),
      intendedIntent = as.character(evaluation$intendedIntent %||% ""),
      suite = as.character(evaluation$suite %||% ""),
      expectedArchetype = as.character(evaluation$expectedArchetype %||% ""),
      expectedRoute = as.character(evaluation$expectedRoute %||% ""),
      expectedFollowup = isTRUE(evaluation$expectedFollowup),
      expectedMissing = paste(as.character(evaluation$expectedMissing %||% character(0)), collapse = ","),
      expectedProfile = jsonlite::toJSON(evaluation$expectedProfile %||% list(), auto_unbox = TRUE, null = "null"),
      expectedThreshold = suppressWarnings(as.numeric(evaluation$expectedThreshold %||% NA_real_)),
      expectedPredictionStatus = as.character(evaluation$expectedPredictionStatus %||% ""),
      stringsAsFactors = FALSE
    )
  })

  if (length(records) == 0) {
    return(data.frame(
      number = integer(0),
      name = character(0),
      datasetGroup = character(0),
      taskType = character(0),
      intendedIntent = character(0),
      suite = character(0),
      expectedArchetype = character(0),
      expectedRoute = character(0),
      expectedFollowup = logical(0),
      expectedMissing = character(0),
      expectedProfile = character(0),
      expectedThreshold = numeric(0),
      expectedPredictionStatus = character(0),
      stringsAsFactors = FALSE
    ))
  }

  do.call(rbind, records)
}

#' Read evaluation metadata without loading example data
#'
#' @param exampleRecord One row from `listWMFMExampleDetails()`.
#' @param package Character. Package containing the examples.
#'
#' @return The specification's evaluation metadata, or an empty list.
#'
#' @keywords internal
#' @noRd
readWMFMEvaluationMetadata = function(exampleRecord, package = "WMFM") {
  examplesPath = system.file("extdata", "examples", package = package)

  if (examplesPath == "" || !dir.exists(examplesPath)) {
    return(list())
  }

  specFile = as.character(exampleRecord$specFile[[1]])
  specPath = file.path(examplesPath, specFile)

  if (!file.exists(specPath)) {
    return(list())
  }

  spec = tryCatch(
    read_yaml(specPath),
    error = function(e) NULL
  )

  if (!is.list(spec)) {
    return(list())
  }

  evaluation = spec$evaluation %||% list()

  if (!is.list(evaluation)) {
    return(list())
  }

  evaluation
}



#' Extract the detected intent from an evaluation result
#'
#' @param result One evaluation result record.
#'
#' @return Character scalar detected follow-up intent.
#' @keywords internal
#' @noRd
getWMFMEvaluationDetectedIntent = function(result) {
  diagnostics = result$diagnostics %||% list()
  objective = diagnostics$researchQuestionObjective %||% list()
  as.character(
    objective$archetype %||%
      diagnostics$followupCategory %||%
      diagnostics$predictionPayload$predictionIntent %||%
      ""
  )
}

#' Extract the observed research-question route from an evaluation result
#'
#' @param result One evaluation result record.
#'
#' @return Character scalar route.
#' @keywords internal
#' @noRd
getWMFMEvaluationObservedRoute = function(result) {
  diagnostics = result$diagnostics %||% list()
  objective = diagnostics$researchQuestionObjective %||% list()
  as.character(objective$route %||% "")
}

#' Extract whether an evaluation result requires follow-up input
#'
#' @param result One evaluation result record.
#'
#' @return Logical scalar.
#' @keywords internal
#' @noRd
getWMFMEvaluationRequiresFollowup = function(result) {
  diagnostics = result$diagnostics %||% list()
  objective = diagnostics$researchQuestionObjective %||% list()
  isTRUE(objective$requiresFollowup)
}

#' Extract observed prediction details from an evaluation result
#'
#' @param result One evaluation result record.
#'
#' @return A list of profile, missing information, threshold, and status.
#' @keywords internal
#' @noRd
getWMFMEvaluationPredictionDetails = function(result) {
  diagnostics = result$diagnostics %||% list()
  objective = diagnostics$researchQuestionObjective %||% list()
  prediction = objective$predictionPayload$predictionResult %||% list()
  answer = objective$answerPayload %||% list()
  comparisonAnswer = identical(objective$archetype, "compare_groups_or_profiles") &&
    is.list(answer) && identical(answer$status, "ok")

  if (isTRUE(comparisonAnswer)) {
    profile = list(
      leftProfile = answer$leftProfile %||% list(),
      rightProfile = answer$rightProfile %||% list()
    )
    missing = character(0)
    status = as.character(answer$status %||% "")
  } else {
    profile = prediction$resolvedPredictorValues %||%
      prediction$suppliedPredictorValues %||%
      objective$profile %||%
      list()
    missing = unique(as.character(
      prediction$missingPredictors %||%
        objective$unsupportedOrMissing %||%
        character(0)
    ))
    status = as.character(prediction$status %||% "")
  }

  threshold = objective$outcomeThreshold %||%
    prediction$outcomeThreshold %||%
    NA_real_

  list(
    profile = profile,
    missing = missing[nzchar(missing)],
    threshold = suppressWarnings(as.numeric(threshold)[[1]]),
    status = status
  )
}

#' @keywords internal
#' @noRd
wmfmEvaluationProfileMatches = function(result) {
  expectedText = as.character(result$expectedProfile %||% "{}")
  expected = tryCatch(jsonlite::fromJSON(expectedText, simplifyVector = FALSE), error = function(e) list())
  if (!length(expected)) {
    return(TRUE)
  }
  observed = getWMFMEvaluationPredictionDetails(result)$profile
  all(vapply(names(expected), function(name) {
    if (is.null(observed[[name]])) {
      return(FALSE)
    }
    identical(tolower(as.character(observed[[name]])), tolower(as.character(expected[[name]]))) ||
      isTRUE(all.equal(suppressWarnings(as.numeric(observed[[name]])), suppressWarnings(as.numeric(expected[[name]]))))
  }, logical(1)))
}

#' @keywords internal
#' @noRd
wmfmEvaluationMissingMatches = function(result) {
  expected = trimws(strsplit(as.character(result$expectedMissing %||% ""), ",", fixed = TRUE)[[1]])
  expected = expected[nzchar(expected)]
  if (!length(expected)) {
    return(TRUE)
  }
  observed = getWMFMEvaluationPredictionDetails(result)$missing
  setequal(expected, observed)
}

#' Run a WMFM example evaluation suite
#'
#' @param numbers Optional integer positions from `listWMFMEvaluationExamples()`.
#' @param names Optional exact example names.
#' @param pattern Optional regular expression matched against example names.
#' @param taskType Optional evaluation task type.
#' @param suite Optional evaluation suite name.
#' @param outputDir Required directory for JSON and summary outputs.
#' @param package Character. Package containing the examples.
#' @param resume Logical. Skip examples with an existing successful JSON result.
#' @param overwrite Logical. Replace an existing output directory.
#' @param continueOnError Logical. Continue after an example fails.
#' @param showProgress Logical. Display example number, elapsed time, and estimated remaining time.
#' @param useExplanationCache Logical. Reuse cached LLM explanations.
#' @param ... Additional arguments passed to `runModel()`.
#'
#' @return Invisibly returns a list containing the manifest and result records.
#' @export
#' @importFrom jsonlite fromJSON toJSON write_json
#' @importFrom utils write.csv
runWMFMEvaluationSuite = function(
    numbers = NULL,
    names = NULL,
    pattern = NULL,
    taskType = NULL,
    suite = NULL,
    outputDir,
    package = "WMFM",
    resume = TRUE,
    overwrite = FALSE,
    continueOnError = TRUE,
    showProgress = TRUE,
    useExplanationCache = FALSE,
    ...) {
  selectors = c(
    !is.null(numbers),
    !is.null(names),
    !is.null(pattern),
    !is.null(taskType),
    !is.null(suite)
  )

  if (sum(selectors) != 1) {
    stop("Specify exactly one of `numbers`, `names`, `pattern`, `taskType`, or `suite`.", call. = FALSE)
  }

  outputDir = path.expand(trimws(as.character(outputDir %||% "")))
  if (!nzchar(outputDir)) {
    stop("`outputDir` must be supplied.", call. = FALSE)
  }

  examples = listWMFMEvaluationExamples(package = package)
  selected = examples

  if (!is.null(numbers)) {
    numbers = as.integer(numbers)
    if (anyNA(numbers) || any(numbers < 1L) || any(numbers > nrow(examples))) {
      stop("`numbers` contains positions outside the available example range.", call. = FALSE)
    }
    selected = examples[numbers, , drop = FALSE]
  } else if (!is.null(names)) {
    selected = examples[examples$name %in% as.character(names), , drop = FALSE]
  } else if (!is.null(pattern)) {
    selected = examples[grepl(pattern, examples$name, perl = TRUE), , drop = FALSE]
  } else if (!is.null(taskType)) {
    selected = examples[examples$taskType %in% as.character(taskType), , drop = FALSE]
  } else if (!is.null(suite)) {
    selected = examples[examples$suite %in% as.character(suite), , drop = FALSE]
  }

  if (nrow(selected) == 0) {
    stop("No examples matched the requested selection.", call. = FALSE)
  }

  if (dir.exists(outputDir) && isTRUE(overwrite)) {
    unlink(outputDir, recursive = TRUE, force = TRUE)
  }
  dir.create(outputDir, recursive = TRUE, showWarnings = FALSE)

  startedAt = Sys.time()
  results = vector("list", nrow(selected))
  completedSeconds = numeric(0)

  for (i in seq_len(nrow(selected))) {
    exampleName = selected$name[[i]]
    safeName = gsub("[^A-Za-z0-9._-]+", "-", exampleName)
    resultPath = file.path(outputDir, paste0(safeName, ".json"))

    if (isTRUE(resume) && file.exists(resultPath)) {
      previous = tryCatch(fromJSON(resultPath, simplifyVector = FALSE), error = function(e) NULL)
      if (is.list(previous) && identical(previous$status, "success")) {
        results[[i]] = previous
        next
      }
    }

    if (isTRUE(showProgress)) {
      cat(sprintf("[%d/%d] %s\n", i, nrow(selected), exampleName))
    }

    exampleStart = Sys.time()
    record = tryCatch({
      info = loadExampleSpec(exampleName, package = package)
      result = do.call(runModel, utils::modifyList(
        list(
          data = info$data,
          formula = stats::as.formula(info$spec$formula),
          modelType = info$spec$modelType,
          dataContext = info$dataContext,
          researchQuestion = info$researchQuestion,
          followupQuestion = info$followupQuestion,
          printOutput = FALSE,
          useExplanationCache = useExplanationCache,
          adjustmentVariables = info$spec$adjustmentVariables %||% character(0)
        ),
        list(...)
      ))
      diagnostics = result$meta$followupDiagnostics %||% list()
      diagnostics$researchQuestionObjective = result$meta$researchQuestionObjective %||% list()
      diagnostics$researchQuestionRoute = result$meta$researchQuestionRoute %||% list()
      generationDiagnostics = result$meta$explanationGenerationDiagnostics %||% list()
      diagnostics$explanationGenerationDiagnostics = generationDiagnostics
      diagnostics$generatedExplanation = result$explanation %||% ""
      diagnostics$assembledPrompt = generationDiagnostics$promptText %||%
        tryCatch(lmToExplanationPrompt(result$model), error = function(e) "")
      payload = fromJSON(buildExplanationPromptDiagnosticsJson(diagnostics), simplifyVector = FALSE)
      list(
        status = "success",
        exampleNumber = selected$number[[i]],
        exampleName = exampleName,
        datasetGroup = selected$datasetGroup[[i]],
        taskType = selected$taskType[[i]],
        intendedIntent = selected$intendedIntent[[i]],
        suite = selected$suite[[i]],
        expectedArchetype = selected$expectedArchetype[[i]],
        expectedRoute = selected$expectedRoute[[i]],
        expectedFollowup = selected$expectedFollowup[[i]],
        expectedMissing = selected$expectedMissing[[i]],
        expectedProfile = selected$expectedProfile[[i]],
        expectedThreshold = selected$expectedThreshold[[i]],
        expectedPredictionStatus = selected$expectedPredictionStatus[[i]],
        packageVersion = as.character(utils::packageVersion(package)),
        diagnostics = payload,
        errorMessage = NULL
      )
    }, error = function(e) {
      list(
        status = "error",
        exampleNumber = selected$number[[i]],
        exampleName = exampleName,
        datasetGroup = selected$datasetGroup[[i]],
        taskType = selected$taskType[[i]],
        intendedIntent = selected$intendedIntent[[i]],
        suite = selected$suite[[i]],
        expectedArchetype = selected$expectedArchetype[[i]],
        expectedRoute = selected$expectedRoute[[i]],
        expectedFollowup = selected$expectedFollowup[[i]],
        expectedMissing = selected$expectedMissing[[i]],
        expectedProfile = selected$expectedProfile[[i]],
        expectedThreshold = selected$expectedThreshold[[i]],
        expectedPredictionStatus = selected$expectedPredictionStatus[[i]],
        packageVersion = tryCatch(as.character(utils::packageVersion(package)), error = function(e2) ""),
        diagnostics = list(),
        errorMessage = conditionMessage(e)
      )
    })

    elapsed = as.numeric(difftime(Sys.time(), exampleStart, units = "secs"))
    record$elapsedSeconds = elapsed
    record$startedAt = format(exampleStart, "%Y-%m-%dT%H:%M:%S%z")
    record$finishedAt = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
    write_json(record, resultPath, pretty = TRUE, auto_unbox = TRUE, null = "null")
    results[[i]] = record
    completedSeconds = c(completedSeconds, elapsed)

    if (isTRUE(showProgress)) {
      remaining = nrow(selected) - i
      eta = if (remaining > 0) mean(completedSeconds) * remaining else 0
      cat(sprintf("Completed in %.1f seconds; estimated remaining %.1f seconds.\n", elapsed, eta))
    }

    if (identical(record$status, "error") && !isTRUE(continueOnError)) {
      stop(record$errorMessage, call. = FALSE)
    }
  }

  results = Filter(Negate(is.null), results)
  manifest = list(
    startedAt = format(startedAt, "%Y-%m-%dT%H:%M:%S%z"),
    finishedAt = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    package = package,
    packageVersion = as.character(utils::packageVersion(package)),
    selectedExamples = selected$name,
    resultCount = length(results)
  )
  write_json(manifest, file.path(outputDir, "run-manifest.json"), pretty = TRUE, auto_unbox = TRUE)

  jsonl = vapply(results, function(x) toJSON(x, auto_unbox = TRUE, null = "null"), character(1))
  writeLines(jsonl, file.path(outputDir, "results.jsonl"), useBytes = TRUE)

  summaryData = data.frame(
    number = vapply(results, function(x) as.integer(x$exampleNumber), integer(1)),
    example = vapply(results, function(x) as.character(x$exampleName), character(1)),
    datasetGroup = vapply(results, function(x) as.character(x$datasetGroup), character(1)),
    taskType = vapply(results, function(x) as.character(x$taskType), character(1)),
    intendedIntent = vapply(results, function(x) as.character(x$intendedIntent), character(1)),
    status = vapply(results, function(x) as.character(x$status), character(1)),
    detectedIntent = vapply(results, getWMFMEvaluationDetectedIntent, character(1)),
    observedRoute = vapply(results, getWMFMEvaluationObservedRoute, character(1)),
    requiresFollowup = vapply(results, getWMFMEvaluationRequiresFollowup, logical(1)),
    expectedArchetype = vapply(results, function(x) as.character(x$expectedArchetype %||% ""), character(1)),
    expectedRoute = vapply(results, function(x) as.character(x$expectedRoute %||% ""), character(1)),
    expectedFollowup = vapply(results, function(x) isTRUE(x$expectedFollowup), logical(1)),
    observedProfile = vapply(results, function(x) jsonlite::toJSON(getWMFMEvaluationPredictionDetails(x)$profile, auto_unbox = TRUE, null = "null"), character(1)),
    observedMissing = vapply(results, function(x) paste(getWMFMEvaluationPredictionDetails(x)$missing, collapse = ","), character(1)),
    observedThreshold = vapply(results, function(x) getWMFMEvaluationPredictionDetails(x)$threshold, numeric(1)),
    observedPredictionStatus = vapply(results, function(x) getWMFMEvaluationPredictionDetails(x)$status, character(1)),
    expectedProfile = vapply(results, function(x) as.character(x$expectedProfile %||% "{}"), character(1)),
    expectedMissing = vapply(results, function(x) as.character(x$expectedMissing %||% ""), character(1)),
    expectedThreshold = vapply(results, function(x) suppressWarnings(as.numeric(x$expectedThreshold %||% NA_real_)), numeric(1)),
    expectedPredictionStatus = vapply(results, function(x) as.character(x$expectedPredictionStatus %||% ""), character(1)),
    archetypeMatch = vapply(results, function(x) {
      expected = as.character(x$expectedArchetype %||% "")
      !nzchar(expected) || identical(getWMFMEvaluationDetectedIntent(x), expected)
    }, logical(1)),
    routeMatch = vapply(results, function(x) {
      expected = as.character(x$expectedRoute %||% "")
      !nzchar(expected) || identical(getWMFMEvaluationObservedRoute(x), expected)
    }, logical(1)),
    followupMatch = vapply(results, function(x) {
      identical(getWMFMEvaluationRequiresFollowup(x), isTRUE(x$expectedFollowup))
    }, logical(1)),
    profileMatch = vapply(results, wmfmEvaluationProfileMatches, logical(1)),
    missingMatch = vapply(results, wmfmEvaluationMissingMatches, logical(1)),
    thresholdMatch = vapply(results, function(x) {
      expected = suppressWarnings(as.numeric(x$expectedThreshold %||% NA_real_))
      if (!is.finite(expected)) {
        return(TRUE)
      }
      observed = getWMFMEvaluationPredictionDetails(x)$threshold
      isTRUE(all.equal(observed, expected))
    }, logical(1)),
    predictionStatusMatch = vapply(results, function(x) {
      expected = as.character(x$expectedPredictionStatus %||% "")
      !nzchar(expected) || identical(getWMFMEvaluationPredictionDetails(x)$status, expected)
    }, logical(1)),
    elapsedSeconds = vapply(results, function(x) as.numeric(x$elapsedSeconds), numeric(1)),
    errorMessage = vapply(results, function(x) as.character(x$errorMessage %||% ""), character(1)),
    stringsAsFactors = FALSE
  )
  write.csv(summaryData, file.path(outputDir, "results-summary.csv"), row.names = FALSE)

  invisible(list(manifest = manifest, results = results, summary = summaryData))
}
