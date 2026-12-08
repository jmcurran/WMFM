testthat::test_that("test Course Follow-Up example exists and loads follow-up question", {
  visibleExamples = listWMFMExamples(package = "WMFM")
  developerExamples = listWMFMExamples(
    package = "WMFM",
    includeTestExamples = TRUE
  )
  testthat::expect_false("test-Course Follow-Up" %in% visibleExamples)
  testthat::expect_true("test-Course Follow-Up" %in% developerExamples)

  info = loadExampleSpec("test-Course Follow-Up")
  testthat::expect_match(
    info$researchQuestion,
    "Do students who attend class regularly and score higher on the mid-term test tend to get better final exam marks\\?"
  )
  testthat::expect_match(
    info$followupQuestion,
    "If I score 10 out of 20 on the test and I attend class regularly what is my predicted mark for the final exam\\?"
  )
})


testthat::test_that("follow-up prediction request is classified and deterministic payload reaches prompt", {
  df = data.frame(
    Exam = c(45, 54, 62, 71, 80, 88),
    Test = c(8, 10, 12, 14, 16, 18),
    Attend = factor(c("not", "not", "regular", "regular", "regular", "regular"), levels = c("not", "regular"))
  )
  model = stats::lm(Exam ~ Attend + Test, data = df)
  followup = "If I score 10 out of 20 on the test and I attend class regularly what is my predicted mark for the final exam?"

  payload = classifyModelFollowupQuestion(followupQuestion = followup)
  payload = enrichFollowupPayloadWithLmPrediction(model = model, followupPayload = payload)

  testthat::expect_identical(payload$category, "prediction_request")
  testthat::expect_identical(payload$predictionResult$status, "ok")
  testthat::expect_equal(as.numeric(payload$predictionResult$resolvedPredictorValues$Test), 10)
  testthat::expect_identical(payload$predictionResult$resolvedPredictorValues$Attend, "regular")

  attr(model, "wmfm_research_question") = "Do students who attend class regularly and score higher on the mid-term test tend to get better final exam marks?"
  attr(model, "wmfm_model_followup_question") = followup
  attr(model, "wmfm_model_followup_payload") = payload
  prompt = lmToExplanationPrompt(model)

  testthat::expect_match(prompt, "WMFM deterministic prediction payload", fixed = TRUE)
  testthat::expect_match(prompt, followup, fixed = TRUE)
  testthat::expect_match(prompt, "Do not answer, quote, paraphrase, or summarise", fixed = TRUE)
  testthat::expect_match(prompt, "Fitted mean prediction:", fixed = TRUE)
  testthat::expect_match(prompt, "Prediction interval for an individual outcome", fixed = TRUE)
  testthat::expect_match(prompt, "WMFM will render the complete numerical follow-up answer separately", fixed = TRUE)
  testthat::expect_match(prompt, "WMFM will append the deterministic numeric follow-up answer", fixed = TRUE)
})

testthat::test_that("test Course Follow-Up never defaults regular attendance to not", {
  df = data.frame(
    Exam = c(45, 54, 62, 71, 80, 88),
    Test = c(8, 10, 12, 14, 16, 18),
    Attend = factor(c("not", "not", "regular", "regular", "regular", "regular"), levels = c("not", "regular"))
  )
  model = stats::lm(Exam ~ Attend + Test, data = df)
  followup = "If I score 10 out of 20 on the test and I attend class regularly what is my predicted mark for the final exam?"

  payload = classifyModelFollowupQuestion(followupQuestion = followup)
  payload = enrichFollowupPayloadWithLmPrediction(model = model, followupPayload = payload)

  if (identical(payload$predictionResult$status, "ok")) {
    testthat::expect_identical(payload$predictionResult$resolvedPredictorValues$Attend, "regular")
  } else {
    testthat::expect_true(payload$predictionResult$status %in% c("needs_input", "clarification_required", "unsupported"))
  }
  testthat::expect_false(identical(payload$predictionResult$resolvedPredictorValues$Attend %||% NULL, "not"))
})

testthat::test_that("deterministic follow-up answer is appended after chat output", {
  df = data.frame(
    Exam = c(45, 54, 62, 71, 80, 88),
    Test = c(8, 10, 12, 14, 16, 18),
    Attend = factor(c("not", "not", "regular", "regular", "regular", "regular"), levels = c("not", "regular"))
  )
  model = stats::lm(Exam ~ Attend + Test, data = df)
  followup = "If I score 10 out of 20 on the test and I attend class regularly what is my predicted mark for the final exam?"
  payload = classifyModelFollowupQuestion(followupQuestion = followup)
  payload = enrichFollowupPayloadWithLmPrediction(model = model, followupPayload = payload)
  attr(model, "wmfm_model_followup_payload") = payload

  out = appendDeterministicFollowupAnswer(
    explanation = "Main research-question answer.",
    model = model
  )

  testthat::expect_match(out, "Main research-question answer\\.\\n\\nFor the follow-up question", perl = TRUE)
  testthat::expect_match(out, "Test is 10", fixed = TRUE)
  testthat::expect_match(out, "Attend is regular", fixed = TRUE)
  testthat::expect_match(out, "95% prediction interval", fixed = TRUE)
  testthat::expect_no_match(out, "all other predictors in the dataset", fixed = TRUE)
})

testthat::test_that("deterministic follow-up failure text only asks for fitted-model predictors", {
  prediction = list(
    status = "needs_input",
    reason = "missing_predictor_values",
    warnings = "Missing fitted-model predictor values: Attend."
  )

  out = buildDeterministicFollowupFailureAnswer(prediction = prediction)

  testthat::expect_match(out, "Only predictors used by the fitted model are required", fixed = TRUE)
  testthat::expect_no_match(out, "all other predictors in the dataset", fixed = TRUE)
})

testthat::test_that("deterministic follow-up answer removes unsafe LLM fallback paragraph", {
  df = data.frame(
    Exam = c(45, 54, 62, 71, 80, 88),
    Test = c(8, 10, 12, 14, 16, 18),
    Attend = factor(c("not", "not", "regular", "regular", "regular", "regular"), levels = c("not", "regular"))
  )
  model = stats::lm(Exam ~ Attend + Test, data = df)
  followup = "If I score 10 out of 20 on the test and I attend class regularly what is my predicted mark for the final exam?"
  payload = classifyModelFollowupQuestion(followupQuestion = followup)
  payload = enrichFollowupPayloadWithLmPrediction(model = model, followupPayload = payload)
  attr(model, "wmfm_model_followup_payload") = payload

  explanation = paste(
    "Main research-question answer.",
    "To predict the final exam mark for this student, the model would need the values for all other predictors in the dataset.",
    sep = "\n\n"
  )

  out = appendDeterministicFollowupAnswer(
    explanation = explanation,
    model = model
  )

  testthat::expect_match(out, "Main research-question answer", fixed = TRUE)
  testthat::expect_no_match(out, "all other predictors in the dataset", fixed = TRUE)
  testthat::expect_match(out, "For the follow-up question", fixed = TRUE)
  testthat::expect_match(out, "WMFM predicts", fixed = TRUE)
  testthat::expect_match(out, "95% prediction interval", fixed = TRUE)
})

testthat::test_that("deterministic follow-up answer is not duplicated", {
  df = data.frame(
    Exam = c(45, 54, 62, 71, 80, 88),
    Test = c(8, 10, 12, 14, 16, 18),
    Attend = factor(c("not", "not", "regular", "regular", "regular", "regular"), levels = c("not", "regular"))
  )
  model = stats::lm(Exam ~ Attend + Test, data = df)
  followup = "If I score 10 out of 20 on the test and I attend class regularly what is my predicted mark for the final exam?"
  payload = classifyModelFollowupQuestion(followupQuestion = followup)
  payload = enrichFollowupPayloadWithLmPrediction(model = model, followupPayload = payload)
  attr(model, "wmfm_model_followup_payload") = payload

  once = appendDeterministicFollowupAnswer(
    explanation = "Main research-question answer.",
    model = model
  )
  twice = appendDeterministicFollowupAnswer(
    explanation = once,
    model = model
  )

  testthat::expect_identical(twice, once)
})

testthat::test_that("deterministic follow-up answer removes LLM-authored prediction sentences from same paragraph", {
  df = data.frame(
    Exam = c(45, 54, 62, 71, 80, 88),
    Test = c(8, 10, 12, 14, 16, 18),
    Attend = factor(c("not", "not", "regular", "regular", "regular", "regular"), levels = c("not", "regular"))
  )
  model = stats::lm(Exam ~ Attend + Test, data = df)
  followup = "If I score 10 out of 20 on the test and I attend class regularly what is my predicted mark for the final exam?"
  payload = classifyModelFollowupQuestion(followupQuestion = followup)
  payload = enrichFollowupPayloadWithLmPrediction(model = model, followupPayload = payload)
  payload$predictionResult$fittedPrediction = 49.8773
  payload$predictionResult$predictionInterval = list(
    fit = 49.8773,
    lwr = 26.9374,
    upr = 72.8173,
    level = 0.95
  )
  attr(model, "wmfm_model_followup_payload") = payload

  explanation = paste(
    "Main research-question answer. If a student scores 10 on the mid-term test and attends class regularly, the expected final exam mark is 49.8773. A 95% prediction interval for an individual student's final mark is from 26.9374 to 72.8173.",
    collapse = " "
  )

  out = appendDeterministicFollowupAnswer(
    explanation = explanation,
    model = model
  )

  testthat::expect_match(out, "Main research-question answer", fixed = TRUE)
  testthat::expect_no_match(out, "49.8773", fixed = TRUE)
  testthat::expect_no_match(out, "26.9374", fixed = TRUE)
  testthat::expect_match(out, "\\n\\nFor the follow-up question", perl = TRUE)
  testthat::expect_match(out, "49.88", fixed = TRUE)
  testthat::expect_match(out, "26.94", fixed = TRUE)
})

testthat::test_that("follow-up filtering keeps ordinary explanation sentences", {
  testthat::skip_if_not_installed("s20x")
  data(course.df, package = "s20x", envir = environment())
  model = stats::lm(Exam ~ Attend + Test, data = course.df)
  followup = "What is the predicted exam mark if I attend and get 12 in the test?"
  payload = classifyModelFollowupQuestion(followupQuestion = followup)
  payload = enrichFollowupPayloadWithLmPrediction(model = model, followupPayload = payload)
  testthat::expect_identical(payload$predictionResult$status, "ok")
  attr(model, "wmfm_model_followup_payload") = payload

  # Sentences of the kind the previous word-based filter removed: they mention
  # "expected" together with "with", "when" or "if", but they explain the
  # model rather than answer the follow-up.
  keepSentences = c(
    "Do students who attend class regularly and score higher on the test tend to get better exam marks?",
    "For a student with an average test mark of about 11.6, the expected exam mark is 47 for those who did not attend regularly (95% confidence interval 44 to 51) and 55 for those who did (53 to 58).",
    "For each one-point increase in the test mark, the expected exam mark rises by about 3.5, with a 95% confidence interval of 3 to 4.",
    "When students attend regularly, the expected exam mark is about 8 higher, with an interval of 3.8 to 12.",
    "If the test mark is 12, a student who attends would be expected to score about 57."
  )
  explanation = paste(
    paste(keepSentences[1:3], collapse = " "),
    paste(keepSentences[4:5], collapse = " "),
    sep = "\n\n"
  )

  out = appendDeterministicFollowupAnswer(explanation = explanation, model = model)

  for (sentence in keepSentences) {
    testthat::expect_true(grepl(sentence, out, fixed = TRUE), info = sentence)
  }
  testthat::expect_match(out, "\n\nFor the follow-up question", perl = TRUE)
})

testthat::test_that("follow-up filtering removes restatements of WMFM's follow-up numbers", {
  testthat::skip_if_not_installed("s20x")
  data(course.df, package = "s20x", envir = environment())
  model = stats::lm(Exam ~ Attend + Test, data = course.df)
  followup = "What is the predicted exam mark if I attend and get 12 in the test?"
  payload = classifyModelFollowupQuestion(followupQuestion = followup)
  payload = enrichFollowupPayloadWithLmPrediction(model = model, followupPayload = payload)
  prediction = payload$predictionResult
  attr(model, "wmfm_model_followup_payload") = payload

  fit = format(round(prediction$fittedPrediction, 1), nsmall = 1)
  lower = format(round(prediction$predictionInterval$lwr, 1), nsmall = 1)
  upper = format(round(prediction$predictionInterval$upr, 1), nsmall = 1)
  restatements = c(
    paste0("A student who attends and scores 12 on the test has a predicted exam mark of ", fit, "."),
    paste0("The 95% prediction interval runs from ", lower, " to ", upper, ".")
  )
  explanation = paste(c("Attendance is associated with higher exam marks.", restatements), collapse = " ")

  out = appendDeterministicFollowupAnswer(explanation = explanation, model = model)

  testthat::expect_match(out, "Attendance is associated with higher exam marks.", fixed = TRUE)
  for (sentence in restatements) {
    testthat::expect_false(grepl(sentence, out, fixed = TRUE), info = sentence)
  }

  testthat::expect_false(isLlmFollowupPredictionSentence(
    "For a student with an average test mark, the expected exam mark is 55 (53 to 58).",
    prediction = prediction
  ))
  testthat::expect_true(isLlmFollowupPredictionSentence(
    paste0("For the follow-up question, the expected mark is ", fit, "."),
    prediction = prediction
  ))
})

testthat::test_that("an ordinary paragraph mentioning data values is not treated as a failed follow-up", {
  testthat::expect_false(isConflictingLlmFollowupPredictionParagraph(
    "The predicted values follow the dataset closely, and the model cannot make causal claims."
  ))
  testthat::expect_true(isConflictingLlmFollowupPredictionParagraph(
    "To predict the final exam mark, the model would need values for all other predictors in the dataset."
  ))
})
