# WMFM acceptance-test harness (developer only; not part of the package).
#
# Runs the checklist's explanation scenarios through the real app server
# (shiny::testServer(), the same server code a browser session uses) with a
# real language model, and writes an HTML report for manual assessment.
# Nothing here calls a language model until you call runAcceptance() with
# dryRun = FALSE.
#
# Usage, from the package root in a fresh R session:
#
#   source("dev/acceptance/acceptance-harness.R")
#
#   # Optional, no language model: check that every scenario fits and that
#   # WMFM's own numbers match the expected values.
#   runAcceptance(dryRun = TRUE)
#
#   # Claude (ANTHROPIC_API_KEY set, or a credential saved through the app's
#   # provider setup). `model = NULL` uses WMFM's default Claude model.
#   runAcceptance(provider = "claude")
#
#   # Ollama, for the scenarios the checklist repeats with a second provider.
#   runAcceptance(provider = "ollama", model = "gpt-oss",
#                 scenarios = c("A2", "A5", "A9"))
#
#   # Run one scenario again (for example after a fix), then rebuild the report.
#   runAcceptance(provider = "claude", scenarios = "A4", rerun = TRUE)
#
#   # Rebuild a report without running anything.
#   writeAcceptanceReport("dev/acceptance/runs/claude-default")
#
# Each scenario's result is saved as soon as it finishes, in
# <outputDir>/results/<id>.rds. A later call skips scenarios that already have
# a live result, so an interrupted run carries on where it stopped. Use
# `rerun = TRUE` (or a vector of scenario ids) to run them again.
#
# Record your assessment in <outputDir>/assessment.csv (Pass, Fail or Note
# for each scenario, with notes). The report shows it when it is rebuilt.
#
# By default the installed WMFM is tested, so install the build under test
# first. `useSourceTree = TRUE` loads the package from this source tree.

local({
  harnessDir = if (!is.null(sys.frame(1)$ofile)) {
    dirname(normalizePath(sys.frame(1)$ofile))
  } else {
    normalizePath("dev/acceptance", mustWork = FALSE)
  }
  assign(".acceptanceHarnessDir", harnessDir, envir = globalenv())
})

source(file.path(.acceptanceHarnessDir, "acceptance-scenarios.R"))

# ---------------------------------------------------------------------------
# Running
# ---------------------------------------------------------------------------

#' Run acceptance scenarios against a real language model
#'
#' @param scenarios Character vector of scenario ids, or NULL for all.
#' @param provider "claude" or "ollama". (OpenAI is not available in this
#'   version of WMFM.)
#' @param model Model name: the Claude model (NULL for WMFM's default), or the
#'   Ollama model.
#' @param ollamaBaseUrl Optional Ollama server URL.
#' @param ollamaThinkLow Passed to the Ollama provider, as in the app.
#' @param outputDir Folder for results and the report. Defaults to
#'   dev/acceptance/runs/<provider>-<model>.
#' @param rerun FALSE to skip scenarios with a saved live result, TRUE to run
#'   all selected scenarios again, or a vector of ids to run again.
#' @param dryRun TRUE to fit and record everything except the explanation, so
#'   no language model is called.
#' @param useSourceTree TRUE to load WMFM from this source tree instead of the
#'   installed package.
#' @param report Write the HTML report at the end.
runAcceptance = function(scenarios = NULL,
                         provider = c("claude", "ollama"),
                         model = NULL,
                         ollamaBaseUrl = NULL,
                         ollamaThinkLow = FALSE,
                         outputDir = NULL,
                         rerun = FALSE,
                         dryRun = FALSE,
                         useSourceTree = FALSE,
                         report = TRUE) {
  provider = match.arg(provider)
  loadWmfmForAcceptance(useSourceTree)

  allScenarios = acceptanceScenarios()
  ids = vapply(allScenarios, `[[`, character(1), "id")
  if (is.null(scenarios)) {
    scenarios = ids
  }
  unknown = setdiff(scenarios, ids)
  if (length(unknown) > 0) {
    stop("Unknown scenario id(s): ", paste(unknown, collapse = ", "),
         ". Known ids: ", paste(ids, collapse = ", "), call. = FALSE)
  }
  selected = allScenarios[match(scenarios, ids)]

  modelLabel = if (is.null(model) || !nzchar(model)) "default" else model
  if (is.null(outputDir)) {
    runName = if (isTRUE(dryRun)) "dry-run" else paste(provider, modelLabel, sep = "-")
    outputDir = file.path(.acceptanceHarnessDir, "runs", gsub("[^A-Za-z0-9._-]", "_", runName))
  }
  resultsDir = file.path(outputDir, "results")
  dir.create(resultsDir, recursive = TRUE, showWarnings = FALSE)

  # Provider settings, for this call only. The app reads these options when a
  # session starts, as it does for a user's saved settings.
  newOptions = list(wmfm.chat_backend = if (isTRUE(dryRun)) "none-dry-run" else provider)
  if (identical(provider, "claude") && !isTRUE(dryRun)) {
    newOptions$wmfm.claude_model = if (identical(modelLabel, "default")) NULL else model
  }
  if (identical(provider, "ollama")) {
    newOptions$wmfm.ollama_model = model
    newOptions$wmfm.ollama_base_url = ollamaBaseUrl
    newOptions$wmfm.ollama_think_low = isTRUE(ollamaThinkLow)
  }
  oldOptions = options(newOptions)
  on.exit(options(oldOptions), add = TRUE)

  if (!isTRUE(dryRun)) {
    # Fail early, before any scenario runs, if the provider is not set up.
    # This creates the provider object only; it does not send a request.
    chat = WMFM:::getChatProvider(
      backend = provider,
      model = if (identical(provider, "ollama")) model else NULL,
      ollamaThinkLow = isTRUE(ollamaThinkLow)
    )
    if (WMFM:::isWmfmDummyChatProvider(chat)) {
      stop(WMFM:::getWmfmDummyChatProviderMessage(chat), call. = FALSE)
    }
  }

  runInfo = list(
    provider = if (isTRUE(dryRun)) "none (dry run)" else provider,
    model = if (isTRUE(dryRun)) "none" else modelLabel,
    dryRun = isTRUE(dryRun),
    wmfmVersion = as.character(utils::packageVersion("WMFM")),
    wmfmSource = if (isTRUE(useSourceTree)) "source tree" else "installed package",
    rVersion = R.version.string
  )

  message(sprintf("WMFM %s (%s). Provider: %s. Model: %s. Output: %s",
                  runInfo$wmfmVersion, runInfo$wmfmSource, runInfo$provider,
                  runInfo$model, normalizePath(outputDir)))

  for (i in seq_along(selected)) {
    sc = selected[[i]]
    path = file.path(resultsDir, paste0(sc$id, ".rds"))
    forceRun = isTRUE(rerun) || (is.character(rerun) && sc$id %in% rerun)

    if (!forceRun && file.exists(path)) {
      previous = readRDS(path)
      finished = if (isTRUE(dryRun)) "dry_run" else "ok"
      if (identical(previous$status, finished)) {
        message(sprintf("[%d/%d] %s: already done, skipped", i, length(selected), sc$id))
        next
      }
    }

    message(sprintf("[%d/%d] %s: %s ...", i, length(selected), sc$id, sc$title))
    result = runAcceptanceScenario(sc, provider, model, ollamaThinkLow, dryRun)
    result$runInfo = runInfo
    saveRDS(result, path)
    message(sprintf("        %s (%.0f s)%s", result$status, result$elapsedSeconds,
                    if (nzchar(result$error)) paste0(": ", result$error) else ""))
  }

  if (isTRUE(report)) {
    reportPath = writeAcceptanceReport(outputDir)
    message("Report: ", normalizePath(reportPath))
    return(invisible(reportPath))
  }

  invisible(outputDir)
}

loadWmfmForAcceptance = function(useSourceTree = FALSE) {
  if (isTRUE(useSourceTree)) {
    repoRoot = normalizePath(file.path(.acceptanceHarnessDir, "..", ".."))
    suppressMessages(devtools::load_all(repoRoot, quiet = TRUE))
  } else {
    loadNamespace("WMFM")
  }
  if (!requireNamespace("s20x", quietly = TRUE)) {
    stop("The s20x package is needed for the Course and Oysters scenarios.", call. = FALSE)
  }
  invisible(TRUE)
}

# Run one scenario through the real app server, as a student would in the
# browser: load the example, set the model and questions, press "Fit model",
# then "Generate explanation".
runAcceptanceScenario = function(sc, provider, model, ollamaThinkLow, dryRun) {
  # Empty WMFM's explanation cache, so every run asks the language model.
  cacheEnv = get(".env_cache", envir = asNamespace("WMFM"))
  rm(list = ls(cacheEnv, all.names = TRUE), envir = cacheEnv)

  startedAt = Sys.time()
  captured = NULL
  warningsSeen = character(0)

  outcome = tryCatch(
    withCallingHandlers(
      {
        shiny::testServer(WMFM:::appServer, {
          session$flushReact()
          session$setInputs(exampleName = sc$example)
          session$setInputs(loadExampleBtn = 1L)

          loadedResearchQuestion = rv$researchQuestion %||% ""
          loadedFollowupQuestion = rv$modelFollowupQuestion %||% ""
          researchQuestion = sc$researchQuestion %||% loadedResearchQuestion
          followupQuestion = sc$followupQuestion %||% loadedFollowupQuestion

          session$setInputs(
            model_type = sc$modelType,
            responseTransformationMode = "both",
            formula_text = sc$formula,
            researchQuestion = researchQuestion,
            modelFollowupQuestion = followupQuestion
          )
          session$setInputs(fit_btn = 1L)

          if (!isTRUE(dryRun)) {
            rv$activeChatBackend = provider
            if (identical(provider, "ollama")) {
              rv$activeOllamaModel = model
              rv$activeOllamaThinkLow = isTRUE(ollamaThinkLow)
            }
            session$setInputs(generateModelExplanationBtn = 1L)
          }

          captured <<- list(
            model = modelFit(),
            explanation = rv$modelExplanation,
            explanationMessage = rv$modelExplanationMessage,
            promptDiagnostics = rv$explanationPromptDiagnostics,
            loadedResearchQuestion = loadedResearchQuestion,
            loadedFollowupQuestion = loadedFollowupQuestion,
            researchQuestion = researchQuestion,
            followupQuestion = followupQuestion
          )
        })
        "done"
      },
      warning = function(w) {
        warningsSeen <<- c(warningsSeen, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      paste("Error:", conditionMessage(e))
    }
  )

  result = list(
    id = sc$id,
    group = sc$group,
    title = sc$title,
    example = sc$example,
    modelType = sc$modelType,
    formula = sc$formula,
    lookFor = sc$lookFor,
    expected = sc$expected,
    reference = acceptanceModelReference(sc$group),
    startedAt = format(startedAt, "%Y-%m-%d %H:%M:%S"),
    elapsedSeconds = as.numeric(difftime(Sys.time(), startedAt, units = "secs")),
    warnings = unique(warningsSeen),
    status = "error",
    error = "",
    explanation = NA_character_
  )

  if (!identical(outcome, "done") || is.null(captured)) {
    result$error = if (identical(outcome, "done")) "The app server did not run." else outcome
    return(result)
  }

  m = captured$model
  result$researchQuestion = captured$researchQuestion
  result$followupQuestion = captured$followupQuestion
  result$loadedResearchQuestion = captured$loadedResearchQuestion
  result$loadedFollowupQuestion = captured$loadedFollowupQuestion

  if (is.null(m)) {
    result$error = "The model was not fitted."
    return(result)
  }

  objective = attr(m, "wmfm_research_question_objective", exact = TRUE)
  followupPayload = attr(m, "wmfm_model_followup_payload", exact = TRUE)
  result$routing = list(
    researchArchetype = objective$archetype %||% "",
    researchRoute = objective$route %||% "",
    researchReason = objective$reason %||% "",
    followupCategory = followupPayload$category %||% "",
    followupRoute = followupPayload$questionRoute$route %||% ""
  )
  result$deterministicResearchAnswer = trimws(WMFM:::addDeterministicResearchQuestionAnswer("", m))
  result$deterministicFollowupAnswer = trimws(WMFM:::appendDeterministicFollowupAnswer("", m))
  result$deterministic = extractDeterministicValues(objective, followupPayload)
  result$prompt = captured$promptDiagnostics$assembledPrompt %||% ""

  if (isTRUE(dryRun)) {
    result$status = "dry_run"
    return(result)
  }

  if (is.null(captured$explanation) || !nzchar(captured$explanation)) {
    result$error = captured$explanationMessage %||%
      "No explanation was produced. Check the provider with WMFM:::getChatProvider()."
    return(result)
  }

  result$explanation = captured$explanation
  result$status = "ok"
  result
}

# WMFM's own computed answers, with the same keys as the expected values.
extractDeterministicValues = function(objective, followupPayload) {
  rows = list()

  number = function(x) {
    if (is.numeric(x) && length(x) == 1) x else NA_real_
  }

  addPrediction = function(prediction, prefix) {
    if (!is.list(prediction) || !identical(prediction$status, "ok") ||
        is.na(number(prediction$fittedPrediction))) {
      return(invisible(NULL))
    }
    ci = prediction$confidenceInterval
    if (is.list(ci)) {
      rows[[length(rows) + 1]] <<- expectedRow(
        paste0(prefix, ".mean"), "", prediction$fittedPrediction,
        number(ci$lwr), number(ci$upr)
      )
    }
    pi = prediction$predictionInterval
    if (is.list(pi) && !is.na(number(pi$lwr))) {
      rows[[length(rows) + 1]] <<- expectedRow(
        paste0(prefix, ".individual"), "", prediction$fittedPrediction,
        number(pi$lwr), number(pi$upr)
      )
    }
  }

  if (inherits(objective, "wmfmQuestionObjective")) {
    if (objective$archetype %in% c("individual_prediction", "expected_response")) {
      payload = if (identical(objective$archetype, "expected_response")) {
        objective$answerPayload
      } else {
        objective$predictionPayload
      }
      prediction = payload$predictionResult
      # A question about an average gets the mean only, as the app reports it.
      if (identical(objective$archetype, "expected_response") && is.list(prediction)) {
        prediction$predictionInterval = NULL
      }
      addPrediction(prediction, "rq")
    } else if (identical(objective$archetype, "compare_groups_or_profiles")) {
      cmp = objective$answerPayload
      if (is.list(cmp) && identical(cmp$status, "ok")) {
        ci = cmp$confidenceInterval
        rows[[length(rows) + 1]] = expectedRow("cmp.first", "", number(cmp$leftExpectedResponse))
        rows[[length(rows) + 1]] = expectedRow("cmp.second", "", number(cmp$rightExpectedResponse))
        rows[[length(rows) + 1]] = expectedRow(
          "cmp.difference", "", number(cmp$difference),
          number(ci$lwr %||% ci$lower), number(ci$upr %||% ci$upper)
        )
      }
    }
  }

  if (is.list(followupPayload)) {
    addPrediction(followupPayload$predictionResult, "fu")
  }

  if (length(rows) == 0) {
    return(emptyValueRows())
  }
  do.call(rbind, rows)
}

# ---------------------------------------------------------------------------
# Report
# ---------------------------------------------------------------------------

#' Write the HTML report for a run folder
#'
#' @param outputDir A folder written by runAcceptance().
#' @return The path of report.html.
writeAcceptanceReport = function(outputDir) {
  resultFiles = list.files(file.path(outputDir, "results"), pattern = "\\.rds$", full.names = TRUE)
  if (length(resultFiles) == 0) {
    stop("No results in ", outputDir, call. = FALSE)
  }
  results = lapply(resultFiles, readRDS)
  order = match(
    vapply(results, `[[`, character(1), "id"),
    vapply(acceptanceScenarios(), `[[`, character(1), "id")
  )
  results = results[order(order)]

  assessment = readOrCreateAssessment(outputDir, results)
  runInfo = results[[length(results)]]$runInfo

  html = c(
    "<!DOCTYPE html>",
    "<html lang=\"en\"><head><meta charset=\"utf-8\">",
    "<title>WMFM acceptance report</title>",
    acceptanceReportStyle(),
    "</head><body>",
    "<h1>WMFM acceptance report</h1>",
    sprintf(
      "<p class=\"meta\">WMFM %s (%s) &middot; Provider: %s &middot; Model: %s &middot; %s &middot; Report written %s</p>",
      esc(runInfo$wmfmVersion), esc(runInfo$wmfmSource), esc(runInfo$provider),
      esc(runInfo$model), esc(runInfo$rVersion), esc(format(Sys.time(), "%Y-%m-%d %H:%M"))
    ),
    if (isTRUE(runInfo$dryRun)) "<p class=\"warn\">Dry run: no explanations were generated.</p>",
    acceptanceCriteriaHtml(),
    acceptanceSummaryHtml(results, assessment),
    unlist(lapply(results, acceptanceScenarioHtml, assessment = assessment)),
    "</body></html>"
  )

  path = file.path(outputDir, "report.html")
  writeLines(html, path, useBytes = TRUE)
  path
}

readOrCreateAssessment = function(outputDir, results) {
  path = file.path(outputDir, "assessment.csv")
  ids = vapply(results, `[[`, character(1), "id")
  titles = vapply(results, `[[`, character(1), "title")

  if (file.exists(path)) {
    assessment = utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
    missing = setdiff(ids, assessment$id)
    if (length(missing) > 0) {
      assessment = rbind(assessment, data.frame(
        id = missing, title = titles[match(missing, ids)], result = "", notes = "",
        stringsAsFactors = FALSE
      ))
      utils::write.csv(assessment, path, row.names = FALSE)
    }
  } else {
    assessment = data.frame(id = ids, title = titles, result = "", notes = "",
                            stringsAsFactors = FALSE)
    utils::write.csv(assessment, path, row.names = FALSE)
  }
  assessment
}

esc = function(x) {
  x = as.character(x %||% "")
  x = gsub("&", "&amp;", x, fixed = TRUE)
  x = gsub("<", "&lt;", x, fixed = TRUE)
  x = gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

`%||%` = function(x, y) if (is.null(x)) y else x

formatNumber = function(x) {
  if (length(x) == 0 || is.na(x)) {
    return("")
  }
  if (abs(x) >= 1 || x == 0) formatC(x, format = "f", digits = 2) else formatC(x, format = "g", digits = 3)
}

formatInterval = function(lower, upper) {
  if (is.na(lower) || is.na(upper)) "" else paste(formatNumber(lower), "to", formatNumber(upper))
}

# Do two sets of values agree (to well within the rounding shown)?
valuesAgree = function(a, b) {
  same = function(x, y) {
    (is.na(x) && is.na(y)) || (!is.na(x) && !is.na(y) && abs(x - y) <= 1e-4 * max(1, abs(y)))
  }
  same(a$estimate, b$estimate) && same(a$lower, b$lower) && same(a$upper, b$upper)
}

acceptanceReportStyle = function() {
  "<style>
body { font-family: system-ui, -apple-system, 'Segoe UI', sans-serif; max-width: 60rem; margin: 2rem auto; padding: 0 1rem; line-height: 1.5; color: #1f2328; }
h1 { margin-bottom: 0.2rem; }
h2 { border-top: 2px solid #d0d7de; padding-top: 1.2rem; margin-top: 2.5rem; }
.meta { color: #57606a; font-size: 0.9rem; }
table { border-collapse: collapse; margin: 0.6rem 0 1rem; font-size: 0.92rem; }
th, td { border: 1px solid #d0d7de; padding: 0.3rem 0.6rem; text-align: left; vertical-align: top; }
th { background: #f6f8fa; }
td.num { text-align: right; font-variant-numeric: tabular-nums; white-space: nowrap; }
.ok { color: #1a7f37; font-weight: 600; }
.bad { color: #cf222e; font-weight: 600; }
.warn { color: #9a6700; font-weight: 600; }
.question { background: #f6f8fa; border-left: 4px solid #0969da; padding: 0.4rem 0.8rem; margin: 0.4rem 0; }
.explanation { border: 1px solid #d0d7de; border-radius: 6px; padding: 0.2rem 1rem; background: #fff; }
.lookfor li { margin: 0.15rem 0; }
.numbers span { display: inline-block; margin: 0.1rem 0.2rem; padding: 0 0.35rem; border-radius: 4px; font-variant-numeric: tabular-nums; }
.numbers .match { background: #dafbe1; }
.numbers .other { background: #fff8c5; }
.flags li { color: #9a6700; }
details { margin: 0.5rem 0; }
details pre { white-space: pre-wrap; font-size: 0.8rem; background: #f6f8fa; padding: 0.6rem; max-height: 30rem; overflow: auto; }
</style>"
}

acceptanceCriteriaHtml = function() {
  c(
    "<h2>What every explanation must do</h2>",
    "<ol>",
    "<li>Explain the model first (what is modelled, the effects with their confidence intervals, how well the model fits) and answer the research question in the final paragraph.</li>",
    "<li>Every number matches the expected values to the rounding shown. The language model must not invent or recompute numbers.</li>",
    "<li>Confidence intervals are uncertainty about a mean or an effect; prediction intervals are the range for one individual. The two are never confused.</li>",
    "<li>No causal claims from observational data.</li>",
    "<li>Any value WMFM assumed (from a fraction, percentage, range or a word such as \"good\") is stated once, in plain words.</li>",
    "<li>No <code>name = value</code> notation, no R code and no internal labels (route names, \"Stage\", <code>stats::predict</code>).</li>",
    "</ol>",
    "<p>The <em>numbers</em> line under each explanation marks numbers that match an expected or WMFM value (green) and others (yellow) to check by eye; years, sample sizes and data ranges are expected to be yellow. The <em>flags</em> list text that may break rule 6. Both are aids, not verdicts.</p>"
  )
}

acceptanceSummaryHtml = function(results, assessment) {
  rows = vapply(results, function(r) {
    agreement = numbersAgreementLabel(r)
    a = assessment[match(r$id, assessment$id), ]
    statusClass = if (r$status %in% c("ok", "dry_run")) "ok" else "bad"
    sprintf(
      "<tr><td><a href=\"#%s\">%s</a></td><td>%s</td><td class=\"%s\">%s</td><td>%s</td><td>%d</td><td>%s</td><td>%s</td></tr>",
      esc(r$id), esc(r$id), esc(r$title), statusClass, esc(r$status), agreement,
      length(acceptanceFlags(r$explanation)), esc(a$result %||% ""), esc(a$notes %||% "")
    )
  }, character(1))

  c(
    "<h2>Summary</h2>",
    "<table><tr><th>Id</th><th>Scenario</th><th>Run</th><th>WMFM numbers vs expected</th><th>Flags</th><th>Your result</th><th>Your notes</th></tr>",
    rows,
    "</table>",
    "<p class=\"meta\">Your result and notes come from <code>assessment.csv</code> in the run folder. Edit it, then rebuild the report with <code>writeAcceptanceReport()</code>.</p>"
  )
}

numbersAgreementLabel = function(r) {
  expected = r$expected
  deterministic = r$deterministic %||% emptyValueRows()
  if ((is.null(expected) || nrow(expected) == 0) && nrow(deterministic) == 0) {
    return("<span class=\"meta\">no computed answer expected</span>")
  }
  comparison = compareExpectedDeterministic(expected, deterministic)
  if (all(comparison$verdict == "agree")) {
    "<span class=\"ok\">agree</span>"
  } else {
    "<span class=\"bad\">check</span>"
  }
}

compareExpectedDeterministic = function(expected, deterministic) {
  if (is.null(expected)) {
    expected = emptyValueRows()
  }
  keys = union(expected$key, deterministic$key)
  do.call(rbind, lapply(keys, function(key) {
    e = expected[expected$key == key, , drop = FALSE]
    d = deterministic[deterministic$key == key, , drop = FALSE]
    verdict = if (nrow(e) == 0) {
      "WMFM gave a value that was not expected"
    } else if (nrow(d) == 0) {
      "WMFM gave no value"
    } else if (valuesAgree(d[1, ], e[1, ])) {
      "agree"
    } else {
      "differ"
    }
    data.frame(
      key = key,
      label = if (nrow(e) > 0) e$label[1] else key,
      expected = if (nrow(e) > 0) paste(formatNumber(e$estimate[1]), formatInterval(e$lower[1], e$upper[1])) else "",
      wmfm = if (nrow(d) > 0) paste(formatNumber(d$estimate[1]), formatInterval(d$lower[1], d$upper[1])) else "",
      verdict = verdict,
      stringsAsFactors = FALSE
    )
  }))
}

# Text that may break rule 6 of the criteria.
acceptanceFlags = function(text) {
  if (is.null(text) || is.na(text) || !nzchar(text)) {
    return(character(0))
  }
  patterns = c(
    "name = value notation" = "\\b[A-Za-z][A-Za-z0-9_.]* = [A-Za-z0-9.-]+",
    "R function or code" = "[A-Za-z0-9_.]+::|\\b(predict|lm|glm|confint|summary)\\(|```",
    "internal label" = "\\b(Stage [0-9]|model_answer|needs_input|needs_clarification|wmfm_[a-z_]+|payload)\\b"
  )
  flags = character(0)
  for (name in names(patterns)) {
    hits = regmatches(text, gregexpr(patterns[[name]], text, perl = TRUE))[[1]]
    if (length(hits) > 0) {
      flags = c(flags, paste0(name, ": ", paste(unique(hits), collapse = "; ")))
    }
  }
  flags
}

# Numbers in the explanation, marked by whether they match a reference value
# at the precision written.
acceptanceNumbersHtml = function(text, referenceValues) {
  if (is.null(text) || is.na(text) || !nzchar(text)) {
    return("")
  }
  # Whole numbers only: not the digits in a name such as PS1, or in "40s";
  # and a hyphen between two numbers ("15-18") is a range, not a minus sign.
  found = regmatches(text, gregexpr(
    "(?<![A-Za-z0-9.])(?:(?<![0-9])-)?[0-9]+(?:[.,][0-9]+)*%?(?![A-Za-z0-9])",
    text,
    perl = TRUE
  ))[[1]]
  if (length(found) == 0) {
    return("")
  }
  referenceValues = referenceValues[is.finite(referenceValues)]
  spans = vapply(unique(found), function(token) {
    isPercent = endsWith(token, "%")
    value = suppressWarnings(as.numeric(gsub("[,%]", "", token)))
    decimals = if (grepl(".", token, fixed = TRUE)) nchar(sub("%$", "", sub("^[^.]*\\.", "", token))) else 0
    # Allow for rounding twice (44.546 -> 44.55 -> 44.6).
    tolerance = 0.55 * 10^(-decimals) + 1e-9
    candidates = c(referenceValues, abs(referenceValues))
    matches = !is.na(value) && (
      any(abs(candidates - value) <= tolerance) ||
        (isPercent && any(abs(100 * candidates - value) <= tolerance))
    )
    sprintf("<span class=\"%s\">%s</span>", if (matches) "match" else "other", esc(token))
  }, character(1))
  paste0("<p class=\"numbers\"><strong>Numbers:</strong> ", paste(spans, collapse = " "), "</p>")
}

explanationHtml = function(text) {
  if (requireNamespace("commonmark", quietly = TRUE)) {
    # Escape HTML first, so anything the language model wrote is shown as text.
    return(commonmark::markdown_html(esc(text)))
  }
  paragraphs = strsplit(text, "\n\\s*\n")[[1]]
  paste0("<p>", gsub("\n", "<br>", esc(paragraphs)), "</p>", collapse = "\n")
}

valuesTableHtml = function(rows, header) {
  if (is.null(rows) || nrow(rows) == 0) {
    return(character(0))
  }
  c(
    sprintf("<table><tr><th>%s</th><th>Value</th><th>95%% interval</th></tr>", header),
    sprintf("<tr><td>%s</td><td class=\"num\">%s</td><td class=\"num\">%s</td></tr>",
            esc(rows$label), vapply(rows$estimate, formatNumber, character(1)),
            mapply(formatInterval, rows$lower, rows$upper)),
    "</table>"
  )
}

acceptanceScenarioHtml = function(r, assessment) {
  questionHtml = function(label, text, loaded) {
    if (is.null(text) || !nzchar(text)) {
      return(sprintf("<div class=\"question\"><strong>%s:</strong> <em>none</em></div>", label))
    }
    note = if (!is.null(loaded) && identical(text, loaded)) " <span class=\"meta\">(as the example loads it)</span>" else ""
    sprintf("<div class=\"question\"><strong>%s:</strong> %s%s</div>", label, esc(text), note)
  }

  deterministic = r$deterministic %||% emptyValueRows()
  comparison = if ((!is.null(r$expected) && nrow(r$expected) > 0) || nrow(deterministic) > 0) {
    compareExpectedDeterministic(r$expected, deterministic)
  } else {
    NULL
  }

  referenceValues = c(
    r$reference$estimate, r$reference$lower, r$reference$upper,
    r$expected$estimate, r$expected$lower, r$expected$upper,
    deterministic$estimate, deterministic$lower, deterministic$upper
  )
  flags = acceptanceFlags(r$explanation)
  a = assessment[match(r$id, assessment$id), ]

  c(
    sprintf("<h2 id=\"%s\">%s. %s</h2>", esc(r$id), esc(r$id), esc(r$title)),
    sprintf("<p class=\"meta\">%s example &middot; %s &middot; <code>%s</code> &middot; run %s, %.0f s &middot; status <span class=\"%s\">%s</span></p>",
            esc(r$example), esc(r$modelType), esc(r$formula), esc(r$startedAt), r$elapsedSeconds,
            if (r$status %in% c("ok", "dry_run")) "ok" else "bad", esc(r$status)),
    questionHtml("Research question", r$researchQuestion, r$loadedResearchQuestion),
    questionHtml("Follow-up question", r$followupQuestion, r$loadedFollowupQuestion),
    if (nzchar(r$error)) sprintf("<p class=\"bad\">%s</p>", esc(r$error)),
    "<h3>What to look for</h3>",
    "<ul class=\"lookfor\">", sprintf("<li>%s</li>", esc(r$lookFor)), "</ul>",
    if (!is.null(comparison)) c(
      "<h3>Expected values and WMFM's own answer</h3>",
      "<table><tr><th>Quantity</th><th>Expected (base R)</th><th>WMFM</th><th></th></tr>",
      sprintf("<tr><td>%s</td><td class=\"num\">%s</td><td class=\"num\">%s</td><td class=\"%s\">%s</td></tr>",
              esc(comparison$label), esc(comparison$expected), esc(comparison$wmfm),
              ifelse(comparison$verdict == "agree", "ok", "bad"), esc(comparison$verdict)),
      "</table>"
    ),
    "<h3>Reference values for this model</h3>",
    valuesTableHtml(r$reference, "Quantity"),
    "<h3>Generated explanation</h3>",
    if (identical(r$status, "ok")) c(
      "<div class=\"explanation\">", explanationHtml(r$explanation), "</div>",
      acceptanceNumbersHtml(r$explanation, referenceValues),
      if (length(flags) > 0) c("<ul class=\"flags\">", sprintf("<li>%s</li>", esc(flags)), "</ul>")
    ) else "<p class=\"meta\">None.</p>",
    if (nzchar(a$result %||% "") || nzchar(a$notes %||% "")) {
      sprintf("<p><strong>Your assessment:</strong> %s. %s</p>", esc(a$result), esc(a$notes))
    },
    "<details><summary>WMFM's deterministic text and routing</summary>",
    sprintf("<p><strong>Research question route:</strong> %s / %s (%s). <strong>Follow-up:</strong> %s / %s.</p>",
            esc(r$routing$researchArchetype), esc(r$routing$researchRoute), esc(r$routing$researchReason),
            esc(r$routing$followupCategory), esc(r$routing$followupRoute)),
    sprintf("<p><strong>Appended research-question answer:</strong> %s</p>",
            esc(if (nzchar(r$deterministicResearchAnswer %||% "")) r$deterministicResearchAnswer else "none")),
    sprintf("<p><strong>Appended follow-up answer:</strong> %s</p>",
            esc(if (nzchar(r$deterministicFollowupAnswer %||% "")) r$deterministicFollowupAnswer else "none")),
    if (length(r$warnings) > 0) sprintf("<p><strong>R warnings:</strong> %s</p>", esc(paste(r$warnings, collapse = " | "))),
    "</details>",
    "<details><summary>Prompt sent to the language model</summary>",
    sprintf("<pre>%s</pre>", esc(r$prompt %||% "")),
    "</details>"
  )
}
