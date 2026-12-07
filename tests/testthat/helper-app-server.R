# Helpers for driving the real app server with shiny::testServer().
#
# localWmfmAppTestEnv() isolates configuration and credentials, records
# notifications and dialogs (state$notifications, state$modals), replaces
# the chat provider with a fake LLM that records the prompts it receives,
# and empties the LLM cache. Call it at the top of a
# test, then use shiny::testServer(appServer, { ... }).

localWmfmAppTestEnv = function(llmReply = "FAKE-LLM-REPLY about exam marks.", env = parent.frame()) {
  withr::local_options(
    list(wmfm.config_dir = withr::local_tempdir(.local_envir = env)),
    .local_envir = env
  )
  withr::local_envvar(
    c(WMFM_DEPLOYED_APP = "0", ANTHROPIC_API_KEY = "", OPENAI_API_KEY = ""),
    .local_envir = env
  )

  rm(list = ls(envir = .env_cache, all.names = TRUE), envir = .env_cache)
  withr::defer(
    rm(list = ls(envir = .env_cache, all.names = TRUE), envir = .env_cache),
    envir = env
  )

  state = new.env(parent = emptyenv())
  state$notifications = list()
  state$prompts = character(0)
  state$modals = character(0)

  fakeChat = structure(
    list(
      chat = function(prompt, ...) {
        state$prompts = c(state$prompts, paste(as.character(prompt), collapse = "\n"))
        llmReply
      }
    ),
    class = "wmfmFakeTestChat"
  )

  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., type = "default") {
      state$notifications[[length(state$notifications) + 1L]] = list(
        type = type,
        text = paste(as.character(ui), collapse = " ")
      )
      invisible("test-notification")
    },
    .package = "WMFM",
    .env = env
  )
  testthat::local_mocked_bindings(
    showModal = function(ui, session = NULL) {
      state$modals = c(state$modals, paste(as.character(ui), collapse = "
"))
      invisible(NULL)
    },
    .package = "WMFM",
    .env = env
  )
  testthat::local_mocked_bindings(
    getChatProvider = function(...) fakeChat,
    .package = "WMFM",
    .env = env
  )

  state
}

# Notifications of one type, as text.
appTestNotifications = function(state, type = NULL) {
  items = state$notifications
  if (!is.null(type)) {
    items = Filter(function(item) identical(item$type, type), items)
  }
  vapply(items, function(item) item$text, character(1))
}

# Write a data frame to a temporary file and return it in the shape
# shiny's fileInput() gives the server.
appTestUpload = function(data, extension = "csv", env = parent.frame()) {
  path = withr::local_tempfile(fileext = paste0(".", extension), .local_envir = env)

  if (identical(extension, "csv")) {
    utils::write.csv(data, path, row.names = FALSE)
  } else {
    uploadedData = data
    save(uploadedData, file = path)
  }

  list(
    name = basename(path),
    size = file.size(path),
    type = "",
    datapath = path
  )
}

appTestExamData = function() {
  data.frame(
    Exam = c(42, 51, 55, 63, 68, 74, 47, 59, 66, 71, 52, 61),
    Test = c(8, 10, 9, 11, 14, 15, 9, 12, 13, 16, 10, 12),
    Attend = rep(c("No", "Yes", "Yes"), 4)
  )
}

# Set the inputs a student fills in before pressing "Fit model".
appTestFit = function(session, formula, modelType = "lm", clicks = 1L,
                      researchQuestion = "How is the exam mark related to the test mark?") {
  session$setInputs(
    model_type = modelType,
    responseTransformationMode = "both",
    researchQuestion = researchQuestion,
    formula_text = formula
  )
  session$setInputs(fit_btn = clicks)
}

# Run `expr` against the real app server. The server is flushed once first,
# as a browser does before a user can act; otherwise an observer with
# `ignoreInit = TRUE` treats the first value a test sets as its initial value
# and never runs. shiny::testServer() attaches shiny, which masks
# WMFM::runExample() for every later test file, so detach it again afterwards
# if it was not attached before.
#
# Driving the whole server is slow (about half the suite's run time), so these
# tests skip on CRAN, where check time is limited. They still run under
# devtools::test() and on GitHub Actions, which set NOT_CRAN=true. Pass
# `onCran = TRUE` to keep a test on CRAN as a smoke test of the server.
withAppTestServer = function(expr, onCran = FALSE) {
  if (!isTRUE(onCran)) {
    testthat::skip_on_cran()
  }

  wasAttached = "package:shiny" %in% search()
  if (!wasAttached) {
    suppressWarnings(suppressPackageStartupMessages(library(shiny)))
    on.exit(
      if ("package:shiny" %in% search()) detach("package:shiny", character.only = TRUE),
      add = TRUE
    )
  }

  eval(substitute(shiny::testServer(appServer, {
    session$flushReact()
    expr
  })), parent.frame())
  invisible(NULL)
}

# The app's UI rendered to HTML, so tests can check what the browser gets
# rather than the R source that builds it.
renderedAppUi = function() {
  paste(as.character(appUI()), collapse = "\n")
}

# The most recent dialog whose HTML matches `pattern`.
appTestModal = function(state, pattern) {
  matches = Filter(function(html) grepl(pattern, html, fixed = TRUE), state$modals)
  if (length(matches) == 0) {
    return("")
  }
  matches[[length(matches)]]
}
