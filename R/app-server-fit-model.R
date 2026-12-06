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

    f        = res$formula
    respName = all.vars(f)[1]

    ## Make sure the response is valid for the selected model
    chk = validateResponseVar(rv$data, respName, input$model_type)
    if (!isTRUE(chk$ok)) {
      showNotification(chk$reason, type = "error", duration = 8)
      return(NULL)
    }


    # Enforce at most 4 distinct predictor variables in the model
    allVarsInFormula = all.vars(f)
    predNames = setdiff(allVarsInFormula, respName)
    predNames = unique(predNames)

    if (length(predNames) > 4) {
      showNotification(buildTooManyPredictorsMessage(predNames), type = "error")
      return(NULL)
    }

    # Work on a copy of the data so we can safely coerce factors
    dfMod = rv$data

    # Anything in the Factors bucket should be treated as a factor
    factorVars = rv$bucketFactors %||% character(0)
    orderedFactorVars = factorVars[vapply(
      factorVars,
      function(variableName) {
        is.ordered(dfMod[[variableName]])
      },
      logical(1)
    )]

    for (v in factorVars) {
      if (is.null(dfMod[[v]])) {
        next
      }

      dfMod[[v]] = coerceWmfmFactor(dfMod[[v]])
    }

    y = dfMod[[respName]]

    # Fit the chosen model type
    if (input$model_type == "lm") {

      # Extract response from dfMod
      resp = dfMod[[respName]]

      # If response is a 2-level factor, convert to numeric 0/1
      if (is.factor(resp) && nlevels(resp) == 2) {

        levs = levels(resp)

        # Map: first level -> 0, second level -> 1
        newY = as.numeric(resp == levs[2])

        showNotification(
          buildLinearModelBinaryFactorRecodingMessage(respName, levs),
          type     = "warning",
          duration = 10
        )

        dfMod[[respName]] = newY
        resp = newY
      }

      # Fit normal lm() model
      fitResult = runWmfmModelFit(function() lm(f, data = dfMod))

    } else if (input$model_type == "logistic") {

      # Extract response
      respName = all.vars(f)[1]
      y = dfMod[[respName]]

      # ---- Case 1: Character with exactly 2 values -> convert to factor ----
      if (is.character(y)) {
        u = unique(na.omit(y))
        if (length(u) == 2) {
          dfMod[[respName]] = factor(y)
          y = dfMod[[respName]]
        } else {
          showNotification(buildLogisticCharacterResponseMessage(respName, length(u)), type = "error")
          return(NULL)
        }
      }

      # ---- Case 2: Factor with exactly 2 levels ----
      if (is.factor(y)) {
        levs = levels(y)
        if (length(levs) != 2) {
          showNotification(buildLogisticFactorResponseMessage(respName, length(levs)), type = "error")
          return(NULL)
        }
      }

      # ---- Case 3: Numeric 0/1 ----
      else if (is.numeric(y)) {
        uy = unique(na.omit(y))
        if (!all(uy %in% c(0, 1))) {
          showNotification(buildLogisticNumericResponseMessage(respName, uy), type = "error")
          return(NULL)
        }
      }

      # ---- Case 4: Anything else -> reject ----
      else {
        showNotification(buildLogisticUnsupportedResponseMessage(), type = "error")
        return(NULL)
      }

      # ---- If we reach here: response is valid ----
      fitResult = runWmfmModelFit(function() glm(f, data = dfMod, family = binomial(link = "logit")))

    } else if (input$model_type == "poisson") {
      if (any(na.omit(y) < 0) || any(na.omit(y) %% 1 != 0)) {
        showNotification(buildPoissonResponseWarningMessage(), type = "warning")
      }
      fitResult = runWmfmModelFit(function() glm(f, data = dfMod, family = poisson(link = "log")))

    } else {
      showNotification(buildUnknownModelTypeMessage(), type = "error")
      return(NULL)
    }

    # A fitting error must not reach the observer (it would end the session),
    # and fit warnings such as perfect separation belong in front of the student.
    if (!isTRUE(fitResult$ok)) {
      showNotification(buildModelFitErrorMessage(fitResult$error), type = "error", duration = NULL)
      return(NULL)
    }

    fitWarningMessage = buildModelFitWarningMessage(fitResult$warnings)
    if (!is.null(fitWarningMessage)) {
      showNotification(fitWarningMessage, type = "warning", duration = NULL)
    }

    m = fitResult$model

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

    researchQuestion = gsub("\"", "\\\"", researchQuestionRaw, fixed = TRUE)
    attr(m, "wmfm_research_question") = researchQuestion
    attr(m, "wmfm_research_question_route") = buildResearchQuestionRoute(
      model = m,
      researchQuestion = researchQuestionRaw
    )
    researchQuestionObjective = buildResearchQuestionObjective(
      model = m,
      researchQuestion = researchQuestionRaw
    )
    attr(m, "wmfm_research_question_objective") = researchQuestionObjective
    followupQuestion = trimws(input$modelFollowupQuestion %||% rv$modelFollowupQuestion %||% "")
    followupClassification = classifyModelFollowupQuestion(followupQuestion = followupQuestion)
    followupClassification = attachQuestionRouteToModelFollowupPayload(
      followupQuestion = followupQuestion,
      followupPayload = followupClassification,
      model = m
    )
    followupClassification = enrichFollowupPayloadWithLmPrediction(
      model = m,
      followupPayload = followupClassification
    )
    followupClassification = enrichFollowupPayloadWithObservationResiduals(
      model = m,
      followupPayload = followupClassification
    )
    followupClassification = enrichFollowupPayloadWithComparableObservations(
      model = m,
      followupPayload = followupClassification
    )
    followupClassification = enrichFollowupPayloadWithUnitChange(
      model = m,
      followupPayload = followupClassification
    )
    followupClassification = enrichFollowupPayloadWithAdjustmentComparison(
      model = m,
      followupPayload = followupClassification
    )
    followupClassification = attachQuestionRouteToModelFollowupPayload(
      followupQuestion = followupQuestion,
      followupPayload = followupClassification,
      model = m
    )
    attr(m, "wmfm_model_followup_question") = followupClassification$originalText
    attr(m, "wmfm_model_followup_payload") = followupClassification
    promptPreview = lmToExplanationPrompt(m)
    rv$explanationPromptDiagnostics = list(
      researchQuestionObjective = researchQuestionObjective,
      followupText = followupClassification$originalText %||% "",
      followupPayload = followupClassification,
      assembledPrompt = promptPreview,
      hasFollowupInPrompt = grepl("Follow-up model question", promptPreview, fixed = TRUE),
      hasPredictionPayloadInPrompt = grepl("WMFM deterministic prediction payload", promptPreview, fixed = TRUE),
      hasSeparateFollowupParagraphInstruction = grepl("separate paragraph after the main research-question answer", promptPreview, fixed = TRUE)
    )

    rv$analysisRecipe = buildAnalysisRecipeFromFit(
      model = m,
      dataSource = recipeDataMetadata$source,
      packageName = recipeDataMetadata$packageName,
      datasetName = recipeDataMetadata$datasetName,
      uploadedFileName = recipeDataMetadata$uploadedFileName,
      variableTransformations = rv$variableTransformations,
      factorVariables = rv$bucketFactors,
      orderedFactorVariables = orderedFactorVars,
      responseTransformationMode = input$responseTransformationMode %||% "both"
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
