# Launch the WMFM app with an example loaded and the questions filled in
# (developer only; not part of the package).
#
# The app is the unchanged WMFM UI and server. A thin wrapper around them does
# what a tester would otherwise do by hand at the start of each manual test:
# choose the example, press "Load example", type the research and follow-up
# questions, and (optionally) press "Fit model" and "Generate explanation".
# It works through the browser, so the app behaves exactly as it does for a
# student. After that, the app is yours to use as normal.
#
# Usage, from the package root:
#
#   source("dev/acceptance/launch-prefilled-app.R")
#
#   # The manual tests (A11 and A12 in the checklist): Course, A2's question,
#   # fitted, with Claude as the provider.
#   launchPrefilledApp(provider = "claude")
#
#   # Anything else.
#   launchPrefilledApp(
#     example = "Course",
#     researchQuestion = "If I attend class and got 15-18 in the test, what will my exam mark be?",
#     followupQuestion = "",
#     fit = TRUE, generate = TRUE
#   )
#
# By default the installed WMFM is used; `useSourceTree = TRUE` loads this
# source tree instead.

launchPrefilledApp = function(example = "Course",
                              researchQuestion = "If I attend class regularly and get 15/20 in the test, what will I get in the final exam?",
                              followupQuestion = "",
                              fit = TRUE,
                              generate = FALSE,
                              provider = NULL,
                              model = NULL,
                              ollamaBaseUrl = NULL,
                              useSourceTree = FALSE,
                              launchBrowser = TRUE,
                              port = NULL) {
  if (isTRUE(useSourceTree)) {
    harnessDir = if (!is.null(sys.frame(1)$ofile)) dirname(sys.frame(1)$ofile) else "dev/acceptance"
    suppressMessages(devtools::load_all(file.path(harnessDir, "..", ".."), quiet = TRUE))
  } else {
    loadNamespace("WMFM")
  }

  # Provider settings, read by the app when a session starts (as a user's
  # saved settings are). NULL leaves the user's own configuration in charge.
  newOptions = list()
  if (!is.null(provider)) {
    newOptions$wmfm.chat_backend = provider
    if (identical(provider, "claude") && !is.null(model)) newOptions$wmfm.claude_model = model
    if (identical(provider, "ollama") && !is.null(model)) newOptions$wmfm.ollama_model = model
  }
  if (!is.null(ollamaBaseUrl)) {
    newOptions$wmfm.ollama_base_url = ollamaBaseUrl
  }
  if (length(newOptions) > 0) {
    oldOptions = options(newOptions)
    on.exit(options(oldOptions), add = TRUE)
  }

  # Clicks a button in the browser, as the tester would.
  clickScript = shiny::tags$script(shiny::HTML(
    "Shiny.addCustomMessageHandler('wmfmAcceptanceClick', function(msg) {
       // Wait msg.delay ms, then click the button once it is on the page and
       // enabled (for up to 60 seconds).
       var tries = 0;
       function attempt() {
         var el = document.getElementById(msg.id);
         if (el && !el.disabled) { el.click(); return; }
         if (++tries < 200) { setTimeout(attempt, 300); }
       }
       setTimeout(attempt, msg.delay || 0);
     });"
  ))

  ui = shiny::tagList(WMFM:::appUI(), clickScript)

  server = function(input, output, session) {
    WMFM:::appServer(input, output, session)

    step = shiny::reactiveVal("choose_example")
    exampleResearchQuestion = shiny::reactiveVal(NULL)

    shiny::observe({
      current = step()

      if (identical(current, "choose_example")) {
        # The example list is filled in when the session starts.
        shiny::req(nzchar(input$exampleName %||% ""))
        if (!identical(input$exampleName, example)) {
          shiny::updateSelectInput(session, "exampleName", selected = example)
          return()
        }
        session$sendCustomMessage("wmfmAcceptanceClick", list(id = "loadExampleBtn"))
        message("Prefilling: ", example, " chosen; Load example pressed")
        step("wait_for_example")
        return()
      }

      if (identical(current, "wait_for_example")) {
        # Loading the example fills in its research question.
        loaded = input$researchQuestion %||% ""
        shiny::req(nzchar(loaded), nzchar(input$formula_text %||% ""))
        exampleResearchQuestion(loaded)
        if (!is.null(researchQuestion)) {
          shiny::updateTextInput(session, "researchQuestion", value = researchQuestion)
        }
        if (!is.null(followupQuestion)) {
          shiny::updateTextAreaInput(session, "modelFollowupQuestion", value = followupQuestion)
        }
        message("Prefilling: example loaded; questions typed")
        step("wait_for_questions")
        return()
      }

      if (identical(current, "wait_for_questions")) {
        # The app types the example's questions again once the page has
        # updated, which can overwrite ours, so check and type them again
        # until they stay.
        wantedResearch = researchQuestion %||% exampleResearchQuestion()
        researchOk = identical(input$researchQuestion, wantedResearch)
        followupOk = is.null(followupQuestion) ||
          identical(input$modelFollowupQuestion %||% "", followupQuestion)
        if (!researchOk || !followupOk) {
          shiny::invalidateLater(1000)
          if (!researchOk) {
            shiny::updateTextInput(session, "researchQuestion", value = wantedResearch)
          }
          if (!followupOk) {
            shiny::updateTextAreaInput(session, "modelFollowupQuestion", value = followupQuestion)
          }
          return()
        }
        if (isTRUE(fit)) {
          session$sendCustomMessage("wmfmAcceptanceClick", list(id = "fit_btn"))
          if (isTRUE(generate)) {
            # The generate button appears once the model is fitted.
            session$sendCustomMessage(
              "wmfmAcceptanceClick",
              list(id = "generateModelExplanationBtn", delay = 3000)
            )
          }
        }
        step("done")
        message("Prefilled: ", example,
                if (isTRUE(fit)) "; Fit model pressed" else "",
                if (isTRUE(fit) && isTRUE(generate)) "; Generate explanation requested" else "")
      }
    })
  }

  `%||%` = function(x, y) if (is.null(x)) y else x

  app = shiny::shinyApp(ui = ui, server = server)
  shiny::runApp(app, launch.browser = launchBrowser, port = port)
}
