testthat::test_that("renderExplanationTeachingSummaryUi puts main pieces first", {
  df = getStats20xExamTestData()[, c("Exam", "Test")]

  model = stats::lm(Exam ~ Test, data = df)
  attr(model, "wmfm_response_noun_phrase") = "exam mark"
  audit = buildModelExplanationAudit(model)
  summary = buildExplanationTeachingSummary(audit = audit, model = model)
  ui = renderExplanationTeachingSummaryUi(summary)
  html = as.character(ui)

  firstPos = regexpr("Main pieces of information used", html, fixed = TRUE)[1]
  secondPos = regexpr("Scale used for the explanation", html, fixed = TRUE)[1]

  testthat::expect_true(firstPos > 0)
  testthat::expect_true(secondPos > 0)
  testthat::expect_lt(firstPos, secondPos)
})

testthat::test_that("buildExplanationTeachingSummary uses student-facing checklist language", {
  df = getStats20xExamTestData()[, c("Exam", "Test")]

  model = stats::lm(Exam ~ Test, data = df)
  attr(model, "wmfm_response_noun_phrase") = "exam mark"
  attr(model, "wmfm_research_question") = "Does Test help explain Exam?"

  audit = buildModelExplanationAudit(model)
  summary = buildExplanationTeachingSummary(audit = audit, model = model)

  testthat::expect_s3_class(summary, "wmfmExplanationTeachingSummary")
  testthat::expect_match(summary$dataDescription, "The explanation starts by orienting the student", fixed = TRUE)
  testthat::expect_match(summary$xChangeDescription, "one predictor goes up by one unit while the other predictors stay fixed", fixed = TRUE)
  testthat::expect_match(summary$mainEffectDescription, "The main result was written", fixed = TRUE)
  testthat::expect_match(summary$researchQuestionLink, "The explanation returns to the research question", fixed = TRUE)

  testthat::expect_identical(
    summary$evidenceTable$section,
    c(
      "Question to answer",
      "Data used",
      "Scale for the result",
      "Starting point",
      "Comparison being described",
      "Uncertainty check"
    )
  )

  testthat::expect_match(
    summary$evidenceTable$summary[[1]],
    "Start by reminding the student what the model is trying to answer:",
    fixed = TRUE
  )
  testthat::expect_match(
    summary$evidenceTable$summary[[3]],
    "Keep the explanation on the original outcome wording",
    fixed = TRUE
  )
})

testthat::test_that("appUI includes explanation and onboarding controls", {
  ui = appUI()
  html = as.character(ui)

  testthat::expect_match(html, "Model Explanation", fixed = TRUE)
  testthat::expect_match(html, "model_explanation", fixed = TRUE)
  testthat::expect_match(html, "WMFM generates an explanation only when you explicitly ask for one.", fixed = TRUE)
  testthat::expect_match(html, "Optional follow-up question", fixed = TRUE)
  testthat::expect_match(html, "modelFollowupQuestion", fixed = TRUE)
  testthat::expect_match(html, "Load a built-in example", fixed = TRUE)
  testthat::expect_match(html, "loadExampleBtn", fixed = TRUE)
  testthat::expect_match(html, "Research question", fixed = TRUE)
  testthat::expect_no_match(html, "Research question (optional)", fixed = TRUE)
})

testthat::test_that("buildExplanationTutorPrompt is constrained by the teaching summary", {
  df = getStats20xExamTestData()[, c("Exam", "Test")]

  model = stats::lm(Exam ~ Test, data = df)
  attr(model, "wmfm_research_question") = "Does Test help explain Exam?"
  attr(model, "wmfm_response_noun_phrase") = "exam mark"
  audit = buildModelExplanationAudit(model)
  summary = buildExplanationTeachingSummary(audit = audit, model = model)

  prompt = buildExplanationTutorPrompt(
    teachingSummary = summary,
    modelExplanation = "Higher test marks are associated with higher exam marks.",
    researchQuestion = "Does Test help explain Exam?"
  )

  testthat::expect_match(prompt, "Use only the information provided below.", fixed = TRUE)
  testthat::expect_match(prompt, "Do not invent new calculations", fixed = TRUE)
  testthat::expect_match(prompt, "Main pieces of information used", fixed = TRUE)
  testthat::expect_match(prompt, "- Data used:", fixed = TRUE)
  testthat::expect_match(prompt, "Research question: Does Test help explain Exam\\?", perl = TRUE)
})

testthat::test_that("buildAppTeachingTutorExplanation uses a chat provider when available", {
  df = getStats20xExamTestData()[, c("Exam", "Test")]

  model = stats::lm(Exam ~ Test, data = df)
  attr(model, "wmfm_response_noun_phrase") = "exam mark"
  audit = buildModelExplanationAudit(model)
  summary = buildExplanationTeachingSummary(audit = audit, model = model)

  fakeChatProvider = list(
    chat = function(prompt) {
      testthat::expect_match(prompt, "friendly statistics tutor", fixed = TRUE)
      "This is a simpler tutor-style explanation."
    }
  )

  out = buildAppTeachingTutorExplanation(
    teachingSummary = summary,
    chatProvider = fakeChatProvider,
    modelExplanation = "Some explanation text."
  )

  testthat::expect_identical(out, "This is a simpler tutor-style explanation.")
})

appTestExplainedSession = function(session) {
  session$setInputs(data_source = "upload")
  session$setInputs(file = appTestUpload(appTestExamData()))
  appTestFit(session, "Exam ~ Test")
  session$setInputs(generateModelExplanationBtn = 1L)
}

testthat::test_that("app server keeps fitted model as the post-fit landing tab", {
  localWmfmAppTestEnv()
  selectedTabs = character(0)
  testthat::local_mocked_bindings(
    updateTabsetPanel = function(session, inputId, selected = NULL, ...) {
      selectedTabs <<- c(selectedTabs, paste0(inputId, "=", selected))
    },
    .package = "WMFM"
  )

  withAppTestServer({
    appTestExplainedSession(session)
  })

  testthat::expect_true("main_tabs=Fitted Model" %in% selectedTabs)
  testthat::expect_false("main_tabs=Model Explanation" %in% selectedTabs)
})

testthat::test_that("optional AI tutor sits in the explanation support accordion after the deterministic sections", {
  localWmfmAppTestEnv()

  withAppTestServer({
    appTestExplainedSession(session)
    html = paste(unlist(output$model_explanation), collapse = " ")

    accordionPos = regexpr("model_explanation_support_accordion", html, fixed = TRUE)[1]
    claimHeadingPos = regexpr("How each sentence was supported", html, fixed = TRUE)[1]
    teachingHeadingPos = regexpr("How to read this explanation", html, fixed = TRUE)[1]
    tutorHeadingPos = regexpr("Optional AI tutor", html, fixed = TRUE)[1]

    testthat::expect_true(accordionPos > 0)
    testthat::expect_true(claimHeadingPos > accordionPos)
    testthat::expect_lt(claimHeadingPos, teachingHeadingPos)
    testthat::expect_lt(teachingHeadingPos, tutorHeadingPos)
  })
})

testthat::test_that("fitting needs a research question", {
  state = localWmfmAppTestEnv()

  withAppTestServer({
    session$setInputs(data_source = "upload")
    session$setInputs(file = appTestUpload(appTestExamData()))
    appTestFit(session, "Exam ~ Test", researchQuestion = "")
    testthat::expect_null(modelFit())
  })

  testthat::expect_match(
    appTestNotifications(state),
    "Please enter the research question before fitting the model.",
    fixed = TRUE,
    all = FALSE
  )
})

testthat::test_that("renderExplanationTutorUi explains unavailable and available tutor states clearly", {
  unavailableUi = renderExplanationTutorUi(text = NULL, available = FALSE)
  unavailableHtml = as.character(unavailableUi)

  testthat::expect_match(
    unavailableHtml,
    "An AI tutor-style explanation is available only when a chat provider is active.",
    fixed = TRUE
  )

  availableUi = renderExplanationTutorUi(
    text = "Here is a simpler explanation.",
    available = TRUE,
    researchQuestion = "Does Test help explain Exam?",
    dataDescription = "The response variable is `Exam`."
  )
  availableHtml = as.character(availableUi)

  testthat::expect_match(availableHtml, "AI tutor-style explanation", fixed = TRUE)
  testthat::expect_match(availableHtml, "Research question:", fixed = TRUE)
  testthat::expect_match(availableHtml, "Here is a simpler explanation.", fixed = TRUE)
})


testthat::test_that("app UI avoids duplicated explanation and output labels", {
  ui = appUI()
  html = as.character(ui)

  testthat::expect_no_match(html, "<h4>Model explanation</h4>", fixed = TRUE)
  testthat::expect_no_match(html, "Summary table", fixed = TRUE)
  testthat::expect_no_match(html, ">Model outputs</button>.*<h4>Model outputs</h4>", perl = TRUE)
  testthat::expect_match(
    html,
    "WMFM generates an explanation only when you explicitly ask for one.",
    fixed = TRUE
  )
})

testthat::test_that("research question input uses one visible label", {
  ui = appUI()
  html = as.character(ui)

  testthat::expect_match(html, "Research question", fixed = TRUE)
  testthat::expect_match(html, "circle-info", fixed = TRUE)
  testthat::expect_match(html, "placeholder=\"For example, how does the expected response change", fixed = TRUE)
  testthat::expect_no_match(html, "<label.*Research question", perl = TRUE)
})


testthat::test_that("model tab groups optional follow-up question with research question", {
  ui = appUI()
  html = as.character(ui)

  testthat::expect_match(html, "Research question", fixed = TRUE)
  testthat::expect_match(html, "Optional follow-up question", fixed = TRUE)
  testthat::expect_match(
    html,
    "Ask an optional follow-up question about the fitted model, predictions, or interpretation.",
    fixed = TRUE
  )
  testthat::expect_match(
    html,
    "Optional: ask a follow-up question about this fitted model.",
    fixed = TRUE
  )
  testthat::expect_no_match(html, "Explain this for a 10-unit increase", fixed = TRUE)

  rqPos = regexpr("Research question", html, fixed = TRUE)[1]
  followupPos = regexpr("Optional follow-up question", html, fixed = TRUE)[1]
  assignPos = regexpr("<h5>Assign explanatory/predictor variables</h5>", html, fixed = TRUE)[1]

  testthat::expect_true(rqPos > 0)
  testthat::expect_true(followupPos > rqPos)
  testthat::expect_true(assignPos > followupPos)
})

testthat::test_that("renderExplanationTeachingSummaryUi includes derived-variable transformation notes when present", {
  df = data.frame(
    price = c(10, 20, 40, 80),
    logPrice = log(c(10, 20, 40, 80)),
    carat = c(1, 2, 3, 4)
  )

  records = list(
    logPrice = createVariableTransformationRecord(
      variable = "logPrice",
      expression = "logPrice = log(price)",
      rhs = "log(price)",
      sourceVariables = "price",
      transformationType = "log",
      inverseType = "exp"
    )
  )

  fit = suppressWarnings(runModel(
    formula = logPrice ~ carat,
    data = df,
    variableTransformations = records,
    generateExplanation = FALSE,
    printOutput = FALSE
  ))

  audit = buildModelExplanationAudit(fit$model)
  summary = buildExplanationTeachingSummary(audit = audit, model = fit$model)
  ui = renderExplanationTeachingSummaryUi(summary)
  html = as.character(ui)

  testthat::expect_match(html, "Derived-variable transformations", fixed = TRUE)
  testthat::expect_match(html, "`logPrice`", fixed = TRUE)
  testthat::expect_match(html, "does not yet automatically back-transform", fixed = TRUE)
})

testthat::test_that("empty model explanation UI offers explicit generation", {
  unavailableUi = buildModelExplanationRequestUi(modelAvailable = FALSE)
  unavailableHtml = as.character(unavailableUi)
  testthat::expect_match(
    unavailableHtml,
    "Fit a model before requesting an explanation.",
    fixed = TRUE
  )

  availableUi = buildModelExplanationRequestUi(modelAvailable = TRUE)
  availableHtml = as.character(availableUi)
  testthat::expect_match(
    availableHtml,
    "No explanation has been generated for this model.",
    fixed = TRUE
  )
  testthat::expect_match(availableHtml, "generateModelExplanationBtn", fixed = TRUE)
  testthat::expect_match(availableHtml, "Explain this model", fixed = TRUE)
  testthat::expect_match(availableHtml, "Try writing your own explanation first", fixed = TRUE)
})

# That an explanation is requested only by the button is tested in
# test-app-server-flows.R (no prompt is sent when a model is fitted).
