makeUnsupportedRouteFakeChat = function(text) {
  env = new.env()
  env$prompts = character()
  env$chat = function(prompt) {
    env$prompts = c(env$prompts, prompt)
    text
  }
  env
}

makeUnsupportedRouteCourseModel = function(question) {
  testthat::skip_if_not_installed("s20x")
  data("course.df", package = "s20x", envir = environment())
  fit = stats::lm(Exam ~ Attend + Test, data = course.df)
  applyModelQuestions(fit, researchQuestion = question, followupQuestion = "")$model
}

makeUnsupportedRouteMtcarsModel = function(question) {
  fit = stats::lm(mpg ~ wt + factor(am), data = mtcars)
  applyModelQuestions(fit, researchQuestion = question, followupQuestion = "")$model
}

test_that("unsupported research-question routes answer with their own reason, not a request for predictor values", {
  questions = c(
    diagnostic = "Is this a good model?",
    threshold = "What is the probability that a student's mark is above 50 if they attend?",
    purpose = "Why are we fitting this model?"
  )

  for (name in names(questions)) {
    model = makeUnsupportedRouteCourseModel(questions[[name]])
    objective = attr(model, "wmfm_research_question_objective", exact = TRUE)
    expect_s3_class(objective, "wmfmQuestionObjective")

    text = buildDeterministicResearchQuestionClarification(objective, model)

    expect_true(nzchar(text), info = name)
    expect_false(grepl("needs more details", text, fixed = TRUE), info = name)
    expect_false(grepl("^Add ", text), info = name)
  }
})

test_that("the causal qualification names the predictor and is about study design", {
  model = makeUnsupportedRouteCourseModel(
    "Does attending class cause students to get higher exam marks?"
  )

  expect_true(isCausalResearchQuestion(model))

  note = buildCausalQuestionQualification(model)

  expect_match(note, "depends on how the data were collected", fixed = TRUE)
  expect_match(note, "assigned at random", fixed = TRUE)
  expect_match(note, "Attend", fixed = TRUE)
  expect_match(note, "Exam", fixed = TRUE)
  expect_false(grepl("regression cannot|can never", note, ignore.case = TRUE))
})

test_that("a causal research question gets the full model explanation followed by the qualification", {
  modelText = paste(
    "The model estimates the mean exam mark from attendance and test score.",
    "Students who attend have a higher estimated mean exam mark than those who do not, after allowing for test score."
  )
  chat = makeUnsupportedRouteFakeChat(modelText)
  model = makeUnsupportedRouteCourseModel(
    "Does attending class cause students to get higher exam marks?"
  )

  expect_false(isSpecialisedResearchQuestionResponse(model))

  out = lmExplanation(model, chat = chat, useCache = FALSE)

  # The LLM was asked for the ordinary explanation, told to describe
  # associations, and told that WMFM adds the note.
  expect_length(chat$prompts, 1L)
  expect_match(chat$prompts[[1]], "Describe the effects as associations", fixed = TRUE)
  expect_match(chat$prompts[[1]], "WMFM adds a note after your explanation", fixed = TRUE)

  # The explanation comes first and the qualification follows it.
  explanationAt = regexpr("The model estimates the mean exam mark", out, fixed = TRUE)
  noteAt = regexpr("depends on how the data were collected", out, fixed = TRUE)
  expect_true(explanationAt > 0)
  expect_true(noteAt > explanationAt)
  expect_false(grepl("needs more details", out, fixed = TRUE))
})

test_that("the causal path is not tied to one data set", {
  chat = makeUnsupportedRouteFakeChat("The model describes fuel economy from weight and transmission.")
  model = makeUnsupportedRouteMtcarsModel("Does a heavier car cause lower fuel economy?")

  testthat::skip_if_not(isCausalResearchQuestion(model))

  out = lmExplanation(model, chat = chat, useCache = FALSE)

  expect_match(out, "^The model describes fuel economy")
  expect_match(out, "depends on how the data were collected", fixed = TRUE)
  expect_match(out, "mpg", fixed = TRUE)
})

test_that("non-causal unsupported routes still skip the language model", {
  chat = makeUnsupportedRouteFakeChat("This should not be used.")
  model = makeUnsupportedRouteCourseModel("Is this a good model?")

  out = lmExplanation(model, chat = chat, useCache = FALSE)

  expect_length(chat$prompts, 0L)
  expect_false(grepl("This should not be used", out, fixed = TRUE))
  expect_match(out, "diagnostic", ignore.case = TRUE)
})
