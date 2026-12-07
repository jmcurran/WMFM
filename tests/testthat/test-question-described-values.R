# Predictor values written the way people write them: in words ("a good mark
# in the test"), as fractions, percentages and ranges. The parsing must not
# depend on particular variable names, so most tests use a made-up data set.

describedValuesModel = function() {
  data = data.frame(
    Yield = c(31, 35, 42, 47, 51, 55, 60, 64, 70, 73, 79, 84),
    Rain = c(10, 14, 18, 22, 25, 29, 33, 36, 40, 44, 47, 50),
    Irrigated = factor(rep(c("No", "Yes"), 6), levels = c("No", "Yes"))
  )
  stats::lm(Yield ~ Irrigated + Rain, data = data)
}

extractedValues = function(model, question) {
  extractPredictionValuesForModel(model, question, allowSingleUnlabelledValue = FALSE)
}

test_that("described numeric values use the predictor's quartiles or median", {
  model = describedValuesModel()
  rain = stats::model.frame(model)$Rain

  high = extractedValues(model, "What yield would a farm get with high rain?")
  low = extractedValues(model, "What yield would a farm get if the rain is low?")
  typical = extractedValues(model, "What yield would a farm get with an average rain value?")

  expect_identical(high$Rain, format(round(unname(stats::quantile(rain, 0.75)), 2)))
  expect_identical(low$Rain, format(round(unname(stats::quantile(rain, 0.25)), 2)))
  expect_identical(typical$Rain, format(round(stats::median(rain), 2)))
  expect_match(attr(high, "wmfmAssumedPredictorValues")$Rain$explanation, "upper quartile of Rain", fixed = TRUE)
  expect_match(attr(low, "wmfmAssumedPredictorValues")$Rain$explanation, "lower quartile of Rain", fixed = TRUE)
})

test_that("fractions, out-of marks and ranges are read for any predictor name", {
  model = describedValuesModel()

  expect_identical(extractedValues(model, "What yield with 30/50 for the rain?")$Rain, "30")
  expect_identical(extractedValues(model, "What yield with 30 out of 50 for the rain?")$Rain, "30")

  ranged = extractedValues(model, "What yield would I get with 20-30 for the rain?")
  expect_identical(ranged$Rain, "25")
  expect_match(attr(ranged, "wmfmAssumedPredictorValues")$Rain$explanation, "used the midpoint", fixed = TRUE)
  expect_identical(extractedValues(model, "What yield with between 20 and 26 for the rain?")$Rain, "23")
})

test_that("percentages are converted to the predictor's scale", {
  data(course.df, package = "s20x")
  model = stats::lm(Exam ~ Attend + Test, data = course.df)

  values = extractedValues(model, "Will I do well if I attend and scored 75% in the test?")
  assumed = attr(values, "wmfmAssumedPredictorValues")$Test

  # Test is marked out of 20, the largest value in the data, so 75% is 15.
  expect_identical(values$Test, "15")
  expect_identical(values$Attend, "Yes")
  expect_match(assumed$explanation, "took the largest value in the data (20) as the maximum", fixed = TRUE)

  percentData = data.frame(Score = c(20, 35, 50, 62, 71, 88), Out = c(3, 5, 6, 8, 9, 12))
  percentModel = stats::lm(Out ~ Score, data = percentData)
  percentValues = extractedValues(percentModel, "What is the outcome for 75% in the score?")
  expect_identical(percentValues$Score, "75")
  expect_null(attr(percentValues, "wmfmAssumedPredictorValues"))
})

test_that("yes/no factors follow ordinary positive and negative wording", {
  model = describedValuesModel()

  expect_identical(extractedValues(model, "What yield if we irrigate and have 30 for the rain?")$Irrigated, NULL)
  expect_identical(extractedValues(model, "What yield if we irrigated and have 30 for the rain?")$Irrigated, "Yes")
  expect_identical(extractedValues(model, "What yield if we never irrigated, with 30 for the rain?")$Irrigated, "No")
  expect_identical(extractedValues(model, "What yield if we don't irrigated, with 30 for the rain?")$Irrigated, "No")
})

test_that("the request for missing values uses plain words, not name = value", {
  model = describedValuesModel()
  question = "Will my farm do well?"
  objective = buildResearchQuestionObjective(model, question)
  attr(model, "wmfm_research_question_route") = buildResearchQuestionRoute(model, question)

  request = buildDeterministicResearchQuestionClarification(objective, model)

  expect_match(request, "Add Irrigated (No or Yes) and Rain (from 10 to 50 in these data", fixed = TRUE)
  expect_match(request, "in your own words", fixed = TRUE)
  expect_false(grepl("=", request, fixed = TRUE))
})

test_that("the example in the request is a wording WMFM understands", {
  model = describedValuesModel()
  request = buildMissingPredictorRequest(model, "Rain")
  example = regmatches(request, regexec('"([^"]+)"', request))[[1]][[2]]

  values = extractedValues(model, paste("What yield if we irrigated, with a", example, "?"))

  expect_identical(values$Rain, sub("^rain of ", "", example))
})

test_that("a vague research question gets the full explanation then the request", {
  model = describedValuesModel()
  question = "Will my farm do well?"
  attr(model, "wmfm_research_question") = question
  attr(model, "wmfm_research_question_route") = buildResearchQuestionRoute(model, question)
  attr(model, "wmfm_research_question_objective") = buildResearchQuestionObjective(model, question)

  chat = list(chat = function(prompt) "Rain and irrigation both raise the yield.")
  answer = lmExplanation(model = model, chat = chat, useCache = FALSE)

  expect_match(answer, "^Rain and irrigation both raise the yield[.]")
  expect_match(answer, "To give a specific prediction", fixed = TRUE)
})

test_that("the prompt tells the language model about assumed values", {
  data(course.df, package = "s20x")
  model = stats::lm(Exam ~ Attend + Test, data = course.df)
  question = "If I attend class regularly and I get a good mark in the test, then will I get a good mark in the final exam?"
  attr(model, "wmfm_research_question_objective") = buildResearchQuestionObjective(model, question)

  block = buildQuestionAwareExplanationPromptBlock(model)

  expect_match(block, "Write the full explanation of the model first", fixed = TRUE)
  expect_match(block, "Test = 14.5, the upper quartile of Test in the data", fixed = TRUE)
  expect_match(block, "State this assumption plainly", fixed = TRUE)
})

test_that("a research-question prediction is not also sent as a follow-up the model must not state", {
  data(course.df, package = "s20x")
  model = stats::lm(Exam ~ Attend + Test, data = course.df)
  question = "Will I do well in the exam if I attend and got 15/20 in the test?"
  attr(model, "wmfm_research_question") = question
  attr(model, "wmfm_research_question_route") = buildResearchQuestionRoute(model, question)
  attr(model, "wmfm_research_question_objective") = buildResearchQuestionObjective(model, question)

  prompt = lmToExplanationPrompt(model)

  expect_match(prompt, "Deterministic 95% individual prediction interval", fixed = TRUE)
  expect_false(grepl("Do not answer, quote, paraphrase, or summarise the numerical follow-up prediction", prompt, fixed = TRUE))
})

test_that("a question about an average response gives the mean and its confidence interval", {
  model = describedValuesModel()

  averaged = attachResearchQuestionToModel(model, "What is the mean yield when we irrigated and the rain is 30?")
  objective = attr(averaged, "wmfm_research_question_objective")
  expect_identical(objective$archetype, "expected_response")
  expect_identical(objective$route, "model_answer")
  expect_length(objective$unsupportedOrMissing, 0)

  expected = stats::predict(model, data.frame(Irrigated = "Yes", Rain = 30), interval = "confidence")
  answer = addDeterministicResearchQuestionAnswer("", averaged)
  expect_match(answer, format(round(expected[[1, "fit"]], 2)), fixed = TRUE)
  expect_match(answer, "confidence interval", fixed = TRUE)
  expect_no_match(answer, "prediction interval", fixed = TRUE)

  # An average still needs every predictor's value.
  partial = attachResearchQuestionToModel(model, "What is the average yield when the rain is 30?")
  expect_identical(attr(partial, "wmfm_research_question_objective")$unsupportedOrMissing, "Irrigated")

  # Asking about an average effect is not a request for a fitted value.
  effect = attachResearchQuestionToModel(model, "What is the average effect of irrigation on yield?")
  expect_identical(attr(effect, "wmfm_research_question_objective")$archetype, "estimate_or_interpret_effect")
})

test_that("a pass or success question without a cutoff gets the prediction, then a request for the rule", {
  model = describedValuesModel()

  noCutoff = attachResearchQuestionToModel(model, "Will my farm succeed if we irrigated and the rain is 30?")
  answer = addDeterministicResearchQuestionAnswer("The model explanation.", noCutoff)
  expect_true(startsWith(answer, "The model explanation."))
  expect_match(answer, "prediction interval", fixed = TRUE)
  expect_match(answer, "pass means Yield is at least", fixed = TRUE)
  expect_match(answer, "Yield ranges from 31 to 84 in these data", fixed = TRUE)
  expect_no_match(answer, "mark", fixed = TRUE)
  expect_lt(
    regexpr("prediction interval", answer, fixed = TRUE),
    regexpr("pass means Yield", answer, fixed = TRUE)
  )

  withCutoff = attachResearchQuestionToModel(
    model,
    "Will my farm succeed if we irrigated and the rain is 30? Success means Yield is at least 50."
  )
  objective = attr(withCutoff, "wmfm_research_question_objective")
  expect_identical(objective$outcomeThreshold, 50)
  expect_identical(objective$route, "model_answer")
  answer = addDeterministicResearchQuestionAnswer("The model explanation.", withCutoff)
  expect_match(answer, "above the supplied threshold of 50", fixed = TRUE)
  expect_no_match(answer, "WMFM needs the rule", fixed = TRUE)
})
