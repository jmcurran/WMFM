#' Register fit model observers
#'
#' Wires formula validation, model fitting, output generation, and reset
#' behaviour for the app server.
#'
#' @param input Shiny input object.
#' @param output Shiny output object.
#' @param session Shiny session object.
#' @param rv App reactive values object.
#' @param modelFit Reactive value containing the fitted model.
#' @param resetModelPage Function that clears model-page state.
#'
#' @return No return value; called for observer side effects.
#'
#' @keywords internal
registerFitModelObservers = function(input, output, session, rv, modelFit, resetModelPage) {
  observeEvent(input$modelFollowupQuestion, {
    rv$modelFollowupQuestion = trimws(input$modelFollowupQuestion %||% "")
  }, ignoreInit = FALSE)

  # -------------------------------------------------------------------
  # Re-route the questions when they are edited after a fit
  # -------------------------------------------------------------------
  # The questions are routed when the model is fitted. If the student edits
  # either one afterwards, route them again (the fitted model is unchanged)
  # and clear the explanation, which answered the old questions. Debounced so
  # this happens once the student pauses typing, not on every key press.
  editedQuestions = shiny::debounce(
    reactive(list(
      research = trimws(input$researchQuestion %||% ""),
      followup = trimws(input$modelFollowupQuestion %||% "")
    )),
    millis = 800
  )

  observeEvent(editedQuestions(), {
    m = modelFit()
    questions = editedQuestions()
    if (is.null(m) || !modelQuestionsChanged(m, questions$research, questions$followup)) {
      return(NULL)
    }

    questionResult = applyModelQuestions(
      model = m,
      researchQuestion = questions$research,
      followupQuestion = questions$followup
    )
    rv$explanationPromptDiagnostics = questionResult$promptDiagnostics
    if (!is.null(rv$analysisRecipe)) {
      rv$analysisRecipe = replaceAnalysisRecipeQuestionPredictions(
        recipe = rv$analysisRecipe,
        model = questionResult$model,
        researchQuestion = questions$research,
        followupPayload = attr(questionResult$model, "wmfm_model_followup_payload", exact = TRUE)
      )
    }

    rv$modelExplanation = NULL
    rv$modelExplanationProvenance = NULL
    rv$modelExplanationAudit = NULL
    rv$modelExplanationTutor = NULL
    rv$modelExplanationMessage = NULL

    modelFit(questionResult$model)
  }, ignoreInit = TRUE)

  # -------------------------------------------------------------------
  # Helper: formula checker
  # -------------------------------------------------------------------
  checkFormula = function(env = parent.frame()) {
    if (is.null(rv$data)) {
      return(list(ok = FALSE, msg = "Load a data set first."))
    }

    # Never use as.formula() on the typed text: it evaluates it. This parses
    # without evaluating and allows only data columns and safe functions.
    parseWmfmFormulaText(
      text = input$formula_text,
      variableNames = names(rv$data),
      env = env
    )
  }


  # -------------------------------------------------------------------
  # Show formula validation status
  # -------------------------------------------------------------------
  output$formula_status = renderUI({
    res = checkFormula()

    statusClass = if (isTRUE(res$ok)) {
      "wmfm-formula-status wmfm-formula-status-ok"
    } else {
      "wmfm-formula-status wmfm-formula-status-error"
    }

    tags$span(class = statusClass, res$msg)
  })

  # -------------------------------------------------------------------
  # Fit model when button clicked (no automatic LLM request)
  # -------------------------------------------------------------------
  observeEvent(input$fit_btn, {

    # Model fitting is deterministic. An LLM explanation is generated only
    # when the student explicitly requests one from the fitted-model page.
    chatProvider = NULL
    rv$chatProvider = NULL
    rv$modelExplanation = NULL
    rv$modelExplanationProvenance = NULL
    rv$modelExplanationTutor = NULL
    rv$modelExplanationMessage = NULL

    res = checkFormula(env = environment())
    if (!res$ok) {
      showNotification(res$msg, type = "error")
      return(NULL)
    }

    f = res$formula

    # One fitting path shared with runModel(), so evaluations fit the same
    # model the student sees. It never signals: errors and warnings come back
    # in the result, so nothing here can end the session.
    fitResult = fitWmfmModel(
      data = rv$data,
      formula = f,
      modelType = input$model_type,
      factorVariables = rv$bucketFactors %||% character(0)
    )

    if (!isTRUE(fitResult$ok)) {
      showNotification(fitResult$error, type = "error", duration = NULL)
      return(NULL)
    }

    for (note in fitResult$notes) {
      showNotification(note, type = "warning", duration = 10)
    }

    fitWarningMessage = buildModelFitWarningMessage(fitResult$warnings)
    if (!is.null(fitWarningMessage)) {
      showNotification(fitWarningMessage, type = "warning", duration = NULL)
    }

    m = fitResult$model
    respName = fitResult$responseName
    predNames = fitResult$predictorNames
    orderedFactorVars = fitResult$orderedFactorVariables

    adjustmentVariables = buildAdjustmentMetadata(
      selectedVariables = rv$adjustmentVariables,
      formulaPredictors = predNames
    )
    attr(m, "wmfm_adjustment_variables") = adjustmentVariables
    m = attachVariableTransformationsToModel(
      model = m,
      formula = f,
      variableTransformations = rv$variableTransformations
    )
    m = attachResponseTransformationModeToModel(
      model = m,
      responseTransformationMode = input$responseTransformationMode %||% "both"
    )

    recipeDataMetadata = resolveAnalysisRecipeDataMetadata(
      dataSource = input$data_source %||% "unknown",
      packageName = input$data_package %||% "",
      datasetName = input$package_dataset %||% "",
      uploadedFileName = if (!is.null(input$file)) input$file$name %||% "" else "",
      loadedExample = rv$loadedExample
    )

    # If this data came from a package, attach package metadata to the model.
    if (identical(recipeDataMetadata$source, "package")) {
      pkg = recipeDataMetadata$packageName
      dsName = recipeDataMetadata$datasetName

      docText = NULL
      if (identical(pkg, "s20x")) {
        docText = getS20xDocText(dsName)
      }

      if (!is.null(docText)) {
        attr(m, "wmfm_dataset_doc") = docText
      }

      attr(m, "wmfm_dataset_name") = dsName
      attr(m, "wmfm_dataset_package") = pkg

      nounPhrase = resolveResponseNounPhrase(m, respName)
      attr(m, "wmfm_response_noun_phrase") = nounPhrase

      rv$modelContext = list(
        responseVar = respName,
        nounPhrase = nounPhrase,
        datasetName = dsName,
        packageName = pkg,
        adjustmentVariables = adjustmentVariables
      )
    }

    # -------------------------------------------------------------
    # Attach user-provided dataset context when data are uploaded
    # -------------------------------------------------------------
    if (identical(recipeDataMetadata$source, "upload")) {

      userCtxRaw = rv$userDatasetContext %||% ""
      userCtxRaw = trimws(userCtxRaw)

      if (nzchar(userCtxRaw)) {

        # Escape double quotes before placing into any prompt text.
        userCtx = gsub("\"", "\\\\\"", userCtxRaw, fixed = TRUE)

        # Reuse the same attribute name the app already uses for s20x docs
        # so downstream LLM helpers can pick it up consistently.
        attr(m, "wmfm_dataset_doc")  = userCtx
        attr(m, "wmfm_dataset_name") = "Uploaded data"

        # Try to maintain the same "nounPhrase" flow you already have
        nounPhrase = resolveResponseNounPhrase(m, respName)
        attr(m, "wmfm_response_noun_phrase") = nounPhrase

        rv$modelContext = list(
          responseVar = respName,
          nounPhrase  = nounPhrase,
          datasetName = "Uploaded data",
          adjustmentVariables = adjustmentVariables
        )
      }
    }

    if (!is.null(rv$loadedExample)) {
      exampleInfo = rv$loadedExample
      exampleName = exampleInfo$name %||% "Example"
      exampleDataContext = trimws(exampleInfo$dataContext %||% "")

      if (nzchar(exampleDataContext)) {
        attr(m, "wmfm_dataset_doc") = exampleDataContext
      }

      attr(m, "wmfm_dataset_name") = paste0(exampleName, " example")
      attr(m, "wmfm_example_name") = exampleName

      nounPhrase = resolveResponseNounPhrase(m, respName)
      attr(m, "wmfm_response_noun_phrase") = nounPhrase

      rv$modelContext = list(
        responseVar = respName,
        nounPhrase = nounPhrase,
        datasetName = paste0(exampleName, " example"),
        adjustmentVariables = adjustmentVariables
      )
    }

    researchQuestionRaw = trimws(input$researchQuestion %||% rv$researchQuestion %||% "")

    if (!nzchar(researchQuestionRaw)) {
      showNotification(
        "Please enter the research question before fitting the model. WMFM uses it to frame the explanation from the start.",
        type = "warning",
        duration = 8
      )
      return(NULL)
    }

    followupQuestion = trimws(input$modelFollowupQuestion %||% rv$modelFollowupQuestion %||% "")
    questionResult = applyModelQuestions(
      model = m,
      researchQuestion = researchQuestionRaw,
      followupQuestion = followupQuestion
    )
    m = questionResult$model
    followupClassification = attr(m, "wmfm_model_followup_payload", exact = TRUE)
    rv$explanationPromptDiagnostics = questionResult$promptDiagnostics

    # Each fit gets its own token. Observers that reset work tied to a fit
    # (contrasts, the student's written explanation) compare tokens, so they
    # do not reset when only the questions change.
    rv$modelFitCount = (rv$modelFitCount %||% 0L) + 1L
    attr(m, "wmfm_fit_token") = rv$modelFitCount

    rv$analysisRecipe = buildAnalysisRecipeFromFit(
      model = m,
      dataSource = recipeDataMetadata$source,
      packageName = recipeDataMetadata$packageName,
      datasetName = recipeDataMetadata$datasetName,
      uploadedFileName = recipeDataMetadata$uploadedFileName,
      variableTransformations = rv$variableTransformations,
      factorVariables = fitResult$factorVariables,
      orderedFactorVariables = orderedFactorVars,
      responseTransformationMode = input$responseTransformationMode %||% "both"
    )
    rv$analysisRecipe = addAnalysisRecipeQuestionPredictions(
      recipe = rv$analysisRecipe,
      model = m,
      researchQuestion = researchQuestionRaw,
      followupPayload = followupClassification
    )

    modelFit(m)

    outputMessages = buildAppOutputMessages(
      equationMethod = "deterministic",
      explanationAvailable = FALSE,
      explanationRequested = !is.null(chatProvider)
    )

    withProgress(message = outputMessages$progressMessage, value = 0, {

      incProgress(0.10, detail = outputMessages$equationDetail)

      equationResults = tryCatch(
        buildAppEquations(
          model = m,
          chatProvider = chatProvider
        ),
        error = function(e) {
          showNotification(
            paste(
              "Deterministic equation generation failed.",
              "You can still use the fitted model and plots.",
              "\nDetails:", conditionMessage(e)
            ),
            type     = "error",
            duration = 10
          )
          return(NULL)
        }
      )

      if (is.null(equationResults)) {
        return(NULL)
      }

      if (isTRUE(equationResults$equationFallbackUsed)) {
        fallbackMessages = buildAppOutputMessages(
          equationMethod = "llm",
          explanationAvailable = FALSE,
          explanationRequested = !is.null(chatProvider)
        )

        showNotification(
          fallbackMessages$fallbackNotification,
          type     = "warning",
          duration = 10
        )
      }

      incProgress(0.25, detail = outputMessages$equationCompleteDetail)

      explanationAudit = buildAppExplanationAudit(model = m)

      incProgress(0.45, detail = outputMessages$updateDetail)

      rv$modelEquations = equationResults$equations
      rv$modelExplanationAudit = explanationAudit

      finishMessages = buildAppOutputMessages(
        equationMethod = equationResults$equationMethodUsed %||% "deterministic",
        explanationAvailable = FALSE,
        explanationRequested = FALSE
      )

      incProgress(0.10, detail = finishMessages$finishDetail)
      incProgress(0.10, detail = finishMessages$doneDetail)
    })
    # After fitting, return to the fitted model tab without calling the LLM
    updateTabsetPanel(session, "main_tabs", selected = "Fitted Model")
  })

  # -------------------------------------------------------------------
  # Reset model
  # -------------------------------------------------------------------
  observeEvent(input$reset_btn, {
    resetModelPage(resetResponse = TRUE)
  })

}
