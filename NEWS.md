# WMFM 1.2.0

This release brings together the changes since WMFM 1.1.4 (July 2026). The entries for the individual development builds (1.1.5.002 onwards) follow this one.

## Students' own explanations

* Fitting a model no longer calls the language model. The Model Explanation tab first gives students a space to write their own explanation, and WMFM generates its explanation only when the student asks for it.
* A toolbar inserts exact results at the cursor: coefficients, confidence intervals, odds ratios, expected-count ratios, fitted values, predicted probabilities, expected counts, and individual predictions with prediction intervals, each on the right scale for linear, logistic and Poisson models. It inserts numbers, not interpretations, so the interpretation stays the student's work.
* Individual predictions are set up by typing predictor values, with a live preview, instead of by choosing an observation.
* "Check my explanation" scores the student's explanation against the grading rubric and gives short, supportive feedback: what they did well and what to revise. It doesn't reveal the generated explanation.

## Research questions and predictions

* Building on the question routing in 1.1.4, WMFM now works out what a research question asks for: a prediction for one individual, an expected (mean) response, a comparison of two groups or profiles, or an explanation of the model. WMFM computes the answer itself, and the language model is told what to say rather than doing the arithmetic.
* A question about one individual gets the full explanation of the model, ending with the prediction and its prediction interval. A question about a mean response gets the fitted mean and its confidence interval, and a comparison of two profiles gets the difference with its confidence interval. Linear, logistic (probability) and Poisson (expected count) models are covered, and confidence intervals for means are kept distinct from prediction intervals.
* Predictor values can be written the way students write them: "15/20", "15 out of 20", "75%", or a range such as "15-18" (WMFM uses the midpoint). Descriptions such as "a good mark" or "high" use the predictor's upper quartile in the data, "low" its lower quartile, and "average" its median. Any value WMFM chooses this way is stated in the explanation. Yes/no factors are recognised from ordinary wording, such as "if I attend" or "if we don't irrigate".
* When a prediction still needs a value, WMFM asks for it in plain words, giving the predictor's range or groups and an example. It doesn't fill in missing values itself.
* Vague outcome wording such as "do well" is treated as a request for a prediction, while questions that need a threshold, such as "will I pass?", still ask for one.
* Editing the research or follow-up question after fitting takes effect without refitting. The generated explanation for the old question is cleared, and contrasts and the student's own explanation are kept.

## Fitting models

* The model formula, and each derived-variable expression, is checked before it runs: it may contain only data columns, numbers, operators and a list of permitted functions. Typing other R code in the formula box no longer runs it, which matters for deployed apps.
* Derived variables accept more: brackets, comparisons, `&`, `|`, `!`, `%in%`, quoted text, and functions such as `mean()`, `sd()`, `ifelse()`, `round()` and `abs()`. For example, `z = (x - mean(x)) / sd(x)` now works.
* A model that can't be fitted, or that has coefficients that can't be estimated (aliased terms), is explained to the student instead of ending the session or failing later. Fit warnings, such as perfect separation in logistic regression, are shown to the student.
* Ordered factors keep their level order, so the first level stays the baseline.
* Logistic regression accepts a TRUE/FALSE response.
* Column names containing underscores, or that are not valid R names, now display correctly in the model formula.
* The model plots leave out the trend line when there are fewer than 10 distinct fitted values, as in a model with only factor predictors.

## Downloadable analysis script

* The script now includes the predictions the app computed, rebuilt with `predict()` and back-transformed as in the app, and every contrast computed on the Contrasts tab, so students can reproduce them.
* Derived variables are computed exactly as in the app.

## Command-line API

* `runModel()` now fits models exactly as the app does, including the app's checks on the response. It gains `factorVariables` and `adjustmentVariables` arguments; existing calls work unchanged.
* `runModel(ollamaBaseUrl = )` applies the URL to that call only, instead of changing the option for the rest of the session.
* Language-model responses are cached under the exact prompt, provider and model, so switching provider or editing the data context gives a fresh explanation. The cache holds at most 500 entries (`options(wmfm.llm_cache_max_entries = )`).
* New `removeWmfmConfigCredential()` removes a saved API key.

## Deployed apps and security

* Developer mode has to be unlocked with the password in each session. A saved setting no longer unlocks it for later sessions, which on a deployed server could include other students' sessions.
* Deployed apps are detected more precisely, and `runWMFMApp()` reports whether it is running as one. Administrators should set `WMFM_DEPLOYED_APP=1`.
* The file of saved credentials is readable only by its owner on macOS and Linux.
* Column names from uploaded files are no longer inserted into the page as HTML.

## Bug fixes

* Computing a contrast for a linear model with an untransformed response no longer ends the session.
* Loading new data after an example no longer keeps the example's data context.
* Messages no longer mention internal development stage numbers.
* `makeWmfmDeterministicCategoryColors()` returns a colour for every category, without warnings. In 1.1.4 it returned `NA` for all but the missing-value label.
* For a logistic model with a 0/1 response whose data start with a 1, the labels for the probability and odds of 0 and 1 were swapped, so the explanation gave effects in the wrong direction. WMFM now always treats 1 as the success, as `glm()` does. This was already the case in 1.1.4.
* With a follow-up prediction question, the model explanation could lose sentences about its effects and confidence intervals, because a filter meant to stop the language model repeating the follow-up answer removed ordinary sentences. The filter now uses WMFM's own follow-up numbers rather than wording.
* Causal research questions get the full explanation followed by a note on what the study design allows, and other unsupported questions give their own reason rather than asking for predictor values.
* When a research question asked for an average or a comparison, the explanation could give the estimate without its confidence interval and WMFM would not add it. WMFM now checks the estimate, both interval bounds and the interval type, and adds its own answer (removing any sentence with a wrong interval) when they are not all there.
* The text clean-up could leave a lower-case letter after a full stop (for example "in these data. for example") when it split a sentence at a semicolon.
* For a Poisson model with a factor predictor, explanations now give the ratio of expected counts between groups with its confidence interval, not only the separate expected counts.
* Explanations of Poisson models whose counts are substantially over-dispersed now say so, and that the confidence intervals are likely too narrow.
* Explanations no longer argue that groups differ because their separate confidence intervals do not overlap.
* Comparisons and intervals are written in ordinary prose: the difference between two settings is described as higher or lower for one than the other, with its interval in words, and intervals are no longer shown in square brackets.
* Confidence intervals for logistic and Poisson models used a t quantile instead of the normal quantile, so they were slightly too wide, especially in small data sets. They now match `confint.default()`.
* If the language model cannot be reached, the app now says so instead of silently showing no explanation.
* Explanations no longer contain a stray capital "For" in the middle of a sentence ("Additionally, For each one-point increase ...").
* The default Ollama model is now `gpt-oss:120b`.
* The answers WMFM adds to an explanation describe predictor values in words ("when Attend is Yes and Test is 15") rather than as `Attend = Yes, Test = 15`.

# WMFM 1.1.6.78

* Stage 50.5: the answers WMFM appends to an explanation describe predictor settings in plain words ("when Attend is Yes and Test is 15") instead of `name = value` notation ("using Attend = Yes, Test = 15"). Comparison answers read "When Attend is Yes and Test is 15, the estimated average Exam is 67.50. When Attend is No and Test is 15, it is 59.49. The estimated average Exam is 8.01 lower when Attend is No and Test is 15 than when Attend is Yes and Test is 15, ...". The prompt to the language model keeps `name = value`.

# WMFM 1.1.6.77

* Stage 50.5: the default Ollama model is now `gpt-oss:120b` instead of `gpt-oss`. On the department Ollama server the plain `gpt-oss` tag is an old model that the server can no longer load (HTTP 500, "unsupported tensor ... size overflows"), so the default failed for anyone who did not choose a model. The app's model selector, the provider status message and the explanation observer now take the default from `wmfmProviderDefaults()` instead of their own copies of the name.

# WMFM 1.1.6.76

* Stage 50.5: the text clean-up that rewrites "for each an increase of one unit in ..." as "for each one-unit increase in ..." always wrote a capital "For", so a sentence such as "Additionally, for each ..." became "Additionally, For each ...". The rewrite now keeps the case of the original "for". Found in the Ollama (gemma4) acceptance run.

# WMFM 1.1.6.75

* Stage 50.5: when the request for an explanation failed (for example, the Ollama server was not running), the app showed no explanation and no reason, because `buildAppExplanation()` discarded the error. The error now reaches the app, which shows the reason in the explanation panel (next to the button to try again) and in a notification, with anything that looks like an API key masked. Developer repeated scoring records the reason with "no explanation returned".

# WMFM 1.1.6.74

* Stage 50.5: confidence intervals for logistic and Poisson models in the confidence-interval table and the explanation prompt used a t quantile with the residual degrees of freedom, because a `glm` also inherits from `lm`. They now use the normal quantile, so they agree with `confint.default()` (for example, the odds multiplier for `am ~ wt` in `mtcars` has upper limit 0.299, not 0.336).

# WMFM 1.1.6.73

* Stage 50.5: comparison answers name the two settings instead of "the second profile ... units lower than the first", and give the interval for the difference in words ("from 57.14 to 65.87 lower"; "from 2.10 lower to 3.40 higher" when it includes zero) rather than as signed second-minus-first bounds. The clean-up step writes compact intervals as "95% confidence interval 44 to 51" instead of "95% confidence interval: [44–51]". The difference label for a linear model with only a factor no longer ends "when No other predictor settings are needed for this quantity".

# WMFM 1.1.6.72

* Stage 50.5: WMFM removes language-model reasoning from whether separate confidence intervals overlap or are far apart (only the clause, when it is joined to a comparison), and the prompt now forbids that reasoning outright rather than only "as the main justification".

# WMFM 1.1.6.71

* Stage 50.5: when a Poisson model's counts are substantially over-dispersed (residual deviance more than 1.5 times its degrees of freedom, and the deviance goodness-of-fit test significant at 5%), the explanation ends with a note that the counts vary more than the model assumes, so its confidence intervals are likely too narrow and the evidence weaker than they suggest. WMFM does not fit a different model.

# WMFM 1.1.6.70

* Stage 50.5: for a Poisson model with a factor predictor, the confidence-interval table and the explanation prompt now include the ratio of expected counts for each level against the first level, with its confidence interval. Previously the prompt gave only the separate expected counts, so the explanation could not state the multiplicative effect of the factor.

# WMFM 1.1.6.69

* Stage 50.5: the clean-up step that splits clauses joined by a semicolon into separate sentences now starts each new sentence with a capital letter, and leaves semicolons inside parentheses alone. It had turned WMFM's own note on predictor values into "in these data. for example".

# WMFM 1.1.6.68

* Stage 50.5: when a research question asks for a prediction, an average or a comparison, WMFM now checks that the explanation gives the whole result (each estimate, and the interval that answers the question with both bounds and the right type) rather than only the point estimate, and adds its own answer when part is missing. A sentence that gives the answer's estimate a wrong interval, including a prediction interval for a mean, is removed.

# WMFM 1.1.6.67

* Stage 50.5: a causal research question ("Does X cause Y?") now gets the full model explanation, followed by a note that whether the association shows cause and effect depends on how the data were collected (random assignment versus observation). Previously it got only a request for predictor values.
* The other unsupported research-question routes (model adequacy, threshold probability, purpose of the analysis) now give their own reason instead of asking for predictor values.

# WMFM 1.1.6.66

* When a follow-up question asks for a prediction, the model explanation keeps its own sentences. Before, WMFM removed any sentence containing "expected" or "predicted" together with "with", "when" or "if", to stop the language model repeating the follow-up answer. That also removed ordinary sentences such as "For a student with an average test mark, the expected exam mark is 47 (44 to 51)", so the explanation could lose its effects and confidence intervals, or be left with sentences that no longer made sense (found in acceptance testing). WMFM still appends its own follow-up answer. It now removes a sentence only when the sentence presents itself as the follow-up answer, or states WMFM's follow-up prediction or interval bounds to three or more significant digits together with the follow-up's predictor values or a second follow-up number. A paragraph is removed as a failed prediction only when it says the prediction itself can't be made, not merely because it mentions values in the dataset.

# WMFM 1.1.6.65

* For a logistic model with a 0/1 response, the explanation, equations and confidence-interval table now always treat 1 as the success, as `glm()` does. Before, WMFM took the first value in the data as the failure, so data that started with a 1 had the labels swapped: the probability of 1 was labelled as the probability of 0, and the odds multiplier for the odds of 1 was labelled as the multiplier for the odds of 0. The numbers were right but the explanation then gave effects in the wrong direction (found in acceptance testing with `am ~ wt` on `mtcars`, which starts with a manual car). This was already the case in 1.1.4. A TRUE/FALSE response now always treats TRUE as the success.

# WMFM 1.1.6.64

* `makeWmfmDeterministicCategoryColors()` gives every category a colour. Before, the string hash started from a value outside R's integer range, so `bitwXor()` returned `NA` with a warning and every category except the missing-value label got `NA` instead of a colour. This was already the case in 1.1.4. It was found in the win-builder check logs, where the function's example printed six warnings.

# WMFM 1.1.6.63

* A research question asking how the response is "related" to a predictor (for example "How is the chance of a manual transmission related to weight?") gets the full explanation. Before, "related" was not recognised as relationship wording, so the question was treated as a request for a fitted value and asked for the predictor.

# WMFM 1.1.6.62

* General research questions that mention an expected value or an average are no longer treated as requests for a fitted value at particular predictor values. Sixteen bundled examples were affected, including "Does the expected number of oysters appear to differ between the study sites?", "Can we predict the price of diamonds on the basis of weight?" and "Do heavier cars ... tend to have lower fuel efficiency, on average?". These got the explanation followed by a request for values that the question never needed (or, in some cases, only the request). Questions asking whether a response differs, how it changes as a predictor increases, what it tends to do, or whether it can be predicted at all, now get the full explanation. A question that states values, or is about the asker, still gets a prediction.
* "How does the expected count at site B compare with site A?" is now split into two profiles and answered with the deterministic comparison, as "versus" and "compared with" already were.
* A new test checks that no bundled example's research question asks the student for predictor values.

# WMFM 1.1.6.61

* Answers about logistic and Poisson predictions no longer end with "Computed with stats::predict(...) for poisson GLM." That note is kept for developer diagnostics only.

# WMFM 1.1.6.60

* A research question asking whether an outcome will pass or succeed, without saying where the cutoff is, now gets the prediction followed by a request for the rule, worded for the data: for example "pass means Yield is at least 58", with the range of the response. Before, the request was dropped when a prediction could be made, and its example always talked about marks. A cutoff stated as "pass means Exam is at least 55" is now recognised, and the answer says whether the prediction is above or below it.

# WMFM 1.1.6.59

* A research question asking for an average or mean response with the predictor values stated (for example "What is the average yield when we irrigated and the rain is 30?") is answered with the fitted mean and its confidence interval. Before, WMFM did not read the values from this wording and asked for all of them. A question about an "average effect" is still treated as a question about an effect.

# WMFM 1.1.6.58

* Documentation for the 1.2.0 release: a user-facing summary of the changes since 1.1.4 (the 1.2.0 entry above), a "Getting started" section in the README, and a package description that covers students' own explanations, deterministic answers to research questions and the downloadable script.

# WMFM 1.1.6.57

* GitHub Actions now runs the full test suite on Windows and macOS as well as Ubuntu. The documentation check and R CMD check still run once, on Ubuntu.

# WMFM 1.1.6.56

* Tests: the tests that drive the whole Shiny server now skip on CRAN, where check time is limited. They take about half the suite's run time. They still run under `devtools::test()` and on GitHub Actions. One of them (loading a bundled example and fitting it) still runs on CRAN as a smoke test of the server. A CRAN-style test run now takes about 60 seconds instead of 127 on a Windows desktop.

# WMFM 1.1.6.55

* Editing the research question or the follow-up question after fitting now takes effect straight away, without refitting. Before, the questions were only read when "Fit model" was pressed, so "Generate explanation" answered the old question while the Model Explanation tab showed the new one. Now, about a second after the student stops typing, WMFM routes the new questions, clears the explanation that answered the old ones (the student generates a new one), and updates the predictions in the downloadable script. Contrasts and the student's own written explanation are kept; they are still cleared when the model is refitted.
* Internal: the app and `runModel()` share one function for attaching the questions to a fitted model (`R/model-question-apply.R`) instead of repeating the routing steps.

# WMFM 1.1.6.54

* A research question that asks about one individual (for example "If I attend class regularly and get a good mark in the test, will I get a good mark in the final exam?") now gets the full explanation: what is being modelled, the estimated effects with their confidence intervals, how much variation the model explains, and then the answer to the question, with the prediction and its prediction interval. Before, the explanation was replaced by one line asking for more values, or by the numerical answer alone, and the language model's explanation was thrown away.
* WMFM reads predictor values written the way students write them, for any variable names:
  * in words: "a good mark in the test" or "high rain" uses the predictor's upper quartile in the data, "poor" or "low" its lower quartile, and "average" or "typical" its median;
  * as "15/20", "15 out of 20" or "75%" (a percentage is converted to the predictor's scale, taking the largest value in the data as the maximum when the scale isn't 0-1 or 0-100);
  * as a range such as "15-18" or "between 15 and 18", which uses the midpoint.
  Any value WMFM chooses this way is stated in the explanation, for example "WMFM used Test = 14.5, the upper quartile of Test in the data".
* A yes/no factor is recognised from ordinary wording ("if I attend", "if we irrigated", "if I don't attend", "never"), not only from course-specific phrases. Questions about "my farm" or "our clinic" are recognised as questions about one individual, as "I" and "the student" already were.
* When a prediction still needs a value, the explanation is followed by a request in plain words, with each predictor's range or groups and an example wording. It no longer asks for `Test = 15`.
* The explanation prompt no longer tells the language model both to give the research-question prediction and not to state it.
* Course-specific wording in the question parser (a predictor called "test", "attend"/"non-attend", "exam") has been replaced by general rules.

# WMFM 1.1.6.53

* The downloaded analysis script now includes the predictions and contrasts the app computed, so a student can rerun them.
  * Predictions: when the research question or the follow-up question asks for a prediction that the app answers, the script has a "Predictions" section that rebuilds it with `predict()`. Linear models give the confidence interval for the mean, plus the prediction interval when one was asked for. A transformed response (for example `log(mpg)`) is back-transformed to the original scale, as in the app. GLM intervals are built on the link scale and then transformed to the probability, odds or expected-count scale, so the script gives the same numbers as the app.
  * Contrasts: each contrast computed on the Contrasts tab adds a section to the script. The section builds the contrast from the weights and the design matrix, uses the same standard or robust (sandwich) standard errors, and shows the mean ratio, odds ratio or ratio of typical means where the app does. Computing the same contrast again does not add a second copy.
  * Names that are not valid R names (such as `study group`) are backquoted in the generated data frames.

# WMFM 1.1.6.52

* Tests: the provider-settings UI test now sets `WMFM_SHOW_DEVELOPER_MODE` itself, so it no longer depends on the machine's environment. It had passed locally (where the variable is set) but failed on GitHub Actions since 1.1.6.41. A new test checks that developer diagnostics are left out of the UI when the variable is unset.

# WMFM 1.1.6.51

* The model plots draw the blue trend line only when there are at least 10 distinct fitted values. A model with only factor predictors has one fitted value per group, so the loess smoother produced console warnings (such as "pseudoinverse used") and no useful line. The downloaded analysis script follows the same rule.
* The trend line now names its method (`loess`), as the downloaded script already did, so ggplot2 no longer prints "`geom_smooth()` using method = 'loess'" each time a plot is drawn.

# WMFM 1.1.6.50

* The model formula on the model page now shows variable names and factor levels as text (`\text{}`). Before, a column name with an underscore, such as `exam_mark`, made MathJax fail with a double-subscript error.
* The model formula is no longer inserted as raw HTML, so a column name in an uploaded file can't add markup to the page.
* A factor whose name isn't valid R syntax (for example `study group`) is now shown with indicator terms in the model formula, instead of as a numeric predictor.

# WMFM 1.1.6.49

* Two student-visible messages no longer say "This stage …": the GLM prediction limit ("Deterministic GLM mean predictions are available only for binomial logistic and Poisson models.") and the Poisson predicted-count note.
* Internal: removed values that were computed and never used (in `buildAppEquations()`, `appServer()`, the developer diagnostics panel, GLM and linear-model prediction, scoring comparison and run-record scoring). No behaviour changes.

# WMFM 1.1.6.48

* Developer mode: the explanation diagnostics now include a question-answer alignment check (score, the individual checks, contradictions found, word count) once an explanation has been generated. It is also in the diagnostics JSON. The check (`diagnoseQuestionAnswerAlignment()`) was added in Stage 49 but never shown.
* Internal: the app and `runModel()` now share `classifyAndRouteModelFollowupQuestion()` for the first routing step, instead of repeating it.
* Internal: removed code that only the tests used and that newer code had replaced: the older explanation-anchor system (`model-explanationAnchor.R`, replaced by the numeric-reference code), `buildAppModelOutputs()`, `buildNumericAnchorUiNote()`, `buildWmfmExplanationAuditSupportNotes()`, `classifyExplanationClaimType()`, `formatExplanationConfidenceInterval()`, `listMetricComparisonMetrics()`, `matchFactorLevelInFollowupText()`, four unused message builders, the unused LLM equation schema `typeLmEquations`, and `removeExpressionWhitespace()`.

# WMFM 1.1.6.47

* Internal: removed 13 functions that nothing called (`renderModelExplanationAuditUi`, `formatBinomialOddsLabel`, `insertCiSectionBreakRows`, `renderModelConfidenceIntervalDetailsUi`, `formatExplanationAnchorInfo`, `formulaExpressionsMatch`, `formatObservationResidualRows`, `validResponseVars`, `buildAdjustmentScoringRubricGuidance`, `orderWmfmAgreementMetrics`, `classifyWmfmScoreDisagreement`, `copyTestOutput`, `storeDeveloperModePasswordHash`). Nothing users see changes.

# WMFM 1.1.6.46

* Internal: `buildWmfmLlmScoringSystemPrompt()` and `buildWmfmLlmScoringUserPrompt()` were defined twice, identically, in `prompt-score.R` and `scoring-llm.R`; the `scoring-llm.R` copies, which silently took precedence, are removed. A test now fails if any function is defined in more than one file.

# WMFM 1.1.6.45

* Deployed-app detection is more precise. CI runners (`CI=true`) and any non-empty `RSTUDIO_PRODUCT` no longer count as deployed; Posit Connect is recognised by `RSTUDIO_PRODUCT` or `POSIT_PRODUCT` being `CONNECT`, and shinyapps.io and Connect also by `R_CONFIG_ACTIVE`. Shiny Server is still recognised by `SHINY_PORT` and `SHINY_SERVER_VERSION`.
* `runWMFMApp()` now writes a line to the console (the server log, when deployed) saying whether WMFM is running as a deployed app and what decided it. A non-interactive session that isn't detected as deployed is told to set `WMFM_DEPLOYED_APP=1` if the app is served to others.
* The README now tells administrators to set `WMFM_DEPLOYED_APP=1` explicitly.

# WMFM 1.1.6.44

* `runModel(ollamaBaseUrl = )` no longer changes the `wmfm.ollama_base_url` option for the rest of the R session; the URL applies to that call only. `runWMFMApp(ollamaBaseUrl = )` sets it while the app runs and restores it when the app stops.
* Messages and warnings from question routing and prediction intervals no longer mention internal development stage numbers (such as "Stage 49.5"). They now describe what is supported.

# WMFM 1.1.6.43

* Derived variables can now use brackets, comparisons (`==`, `!=`, `<`, `<=`, `>`, `>=`), `&`, `|`, `!`, `%in%`, `%%`, quoted text, and the functions `abs()`, `exp()`, `expm1()`, `log2()`, `round()`, `mean()`, `sd()`, `median()`, `min()`, `max()`, `sum()`, `cumsum()`, `ifelse()`, `is.na()`, `c()`, `as.numeric()`, `length()` and `seq_along()`. For example, `z = (x - mean(x)) / sd(x)` and `passed = ifelse(mark >= 50, "yes", "no")` now work; before, even `(` was refused. `mean()`, `sd()`, `median()`, `min()`, `max()` and `sum()` ignore missing values unless `na.rm = FALSE` is given.
* Derived-variable expressions are now checked function by function before they run, as model formulas are, instead of by a list of allowed characters. A refused expression names what it can't use.
* A data column named like a function (for example `log`) no longer stops that function being used in a derived variable.
* The downloaded analysis script now computes derived variables as the app does. Before, `t = 1:nrow(data)` failed in the script, because `data` there meant R's `data()` function.
* New exported `removeWmfmConfigCredential()` removes a saved API key. The README said the app could remove saved keys, but that button was removed on purpose; the README now explains how to replace or remove a key.

# WMFM 1.1.6.42

* Security: developer mode now has to be unlocked with the password in every session. Before this, unlocking it saved `developerModeEnabled: true` to the user config file, and every later session started unlocked, including other students' sessions on a deployed server where the app runs as one user. Any saved `developerModeEnabled` value is now ignored.
* Computing a contrast for a linear model with an untransformed response no longer ends the session.
* Choosing a response before anything has been typed in the formula box no longer fails.
* The end-to-end server tests now also cover the model page (summary, equations, plots, contrasts), choosing a response, derived variables, the data-context dialog, follow-up questions, the student's own explanation, provider settings (adding, editing and removing providers, API keys, and what a deployed app blocks), developer mode and developer scoring. Tests that checked the UI's R source now check the rendered page, and the remaining tests that only checked server source text were removed.

# WMFM 1.1.6.41

* Loading an `.rda` file after an example no longer leaves the example's data context and name attached to the new data's model. All data-loading paths now share one reset step.
* Every `glue()` call now turns a `NULL` value into empty text, instead of making the whole result empty. A test guards against new calls without this.
* New end-to-end tests drive the real app server with `shiny::testServer()`: uploading CSV and `.rda` files, fitting, formula injection, unfittable and aliased models, fit warnings, ordered factors, explanation requests (with a fake language model), editing the data context, loading an example, and the analysis download. Four tests that only checked source text were replaced.

# WMFM 1.1.6.40

* LLM responses (explanations, equations and scores) are now cached under a hash of the exact prompt plus the provider and model. Before this, editing the data context or switching provider (for example from Ollama to Claude) could return the previous explanation, and the cache key depended on a hand-maintained version string. Only the LLM's own text is cached; the deterministic answers are rebuilt on every call. The cache is now limited to 500 entries (`options(wmfm.llm_cache_max_entries = )`), because on a deployed server it is shared by all sessions.
* The explanation prompt no longer loses the whole model summary when an optional value such as the dataset name is missing (`glue()` turns a `NULL` value into an empty result unless told otherwise).
* A model with coefficients that cannot be estimated (aliased terms, for example two variables that always change together or an interaction with an empty cell) is now rejected with an explanation of what to change. Before this, the explanation audit failed: `runModel()` stopped with an unhelpful error and the app silently showed no audit.

# WMFM 1.1.6.39

* The app and `runModel()` now fit models through one shared function, `fitWmfmModel()`, so the evaluation tools (`runExample()`, `score()`, `grade()` and the evaluation suite) fit the same model a student sees. Before this, `runModel()` kept polynomial contrasts for ordered factors, ignored the Factors bucket, and dropped adjustment variables.
* `runModel()` gains `factorVariables` and `adjustmentVariables` arguments. `runExample()` and the evaluation suite now pass each example's adjustment variables, which were already used for scoring but not for generating the explanation.
* Logistic regression now accepts a TRUE/FALSE response in the app. It was accepted by the response check and then rejected as unsupported.
* `runModel()` now applies the app's response checks. For example, Poisson responses must be non-negative whole numbers, where before it warned and fitted anyway.
* The fitted model's call now reads `lm(formula = y ~ x, data = data)` instead of `lm(formula = f, data = dfMod)`.
* The saved-credential configuration file is now readable only by its owner (mode `0600`, folder `0700`) on macOS and Linux. Existing files are tightened the next time they are written.

# WMFM 1.1.6.38

* Security: the model formula typed in the app is now parsed without being evaluated and may contain only data columns, numbers, formula operators and a short list of functions (`log()`, `sqrt()`, `I()`, `exp()` and similar). Previously any R code typed in the formula box ran on the server, which mattered for deployed apps.
* A model that cannot be fitted (for example, a factor with only one level) now shows an explanation instead of ending the session, and fit warnings such as perfect separation in logistic regression are shown to the student instead of only on the console.
* Ordered factors in the Factors bucket now keep their level order, so the first level stays the baseline. Previously their levels were re-sorted alphabetically. Downloaded analysis scripts use the same coding.
* `.gitignore` no longer hides `man/build*.Rd` help pages or the `scripts/*.sh` stage scripts.

# WMFM 1.1.6.37

* Added evaluation diagnostics that preserve the exact prompt, raw provider response, numeric-normalised response, deterministic assembly, post-processed text, final explanation, and cache status.
* Repaired strict-test fixtures for the new optional diagnostics argument and avoided an essentially-perfect-fit warning in diagnostic tests.

# WMFM 1.1.6.32

* Closed the Stage 49.8 question-routing workstream by using the validated objective for clarification wording, repairing the rendered course unit-increase phrase, and capitalising comparison limitations.

# WMFM 1.1.6.31

* Completed the Stage 49.8 question-routing workstream by making missing-predictor clarification order-independent, repairing multiword unit-increase wording, and standardising comparison presentation.

# WMFM 1.1.6.30

* Prevented generic factor-comparison summaries from being appended after specialised research-question answers, improved threshold and comparison wording, and aligned comparison evaluation with the successful answer payload.

# WMFM 1.1.6.29

* Allowed completed question objectives to override preliminary missing-input routes so specialised comparison answers are selected consistently.

# WMFM 1.1.6.27

* Repaired the cross-platform stage runner version bump while retaining the question-routing fixture and behaviour-based test names.

# WMFM 1.1.6.26

* Repaired the question-routing test fixture and renamed the focused tests to describe behaviour rather than a development stage.

# WMFM 1.1.6.24

* Repaired the deterministic-first diagnostic when cached prediction text is unavailable.

# WMFM 1.1.6.18

* Resolved ordinary natural-language numeric profile wording such as 16 in the test so complete individual prediction questions do not incorrectly request missing input.

# WMFM 1.1.6.14

* Treat vague continuous-outcome wording such as "do well" and "good mark" as an individual-prediction request rather than inventing an outcome threshold.
* Continue to require explicit thresholds for pass, fail, success, and other genuinely threshold-based requests through the existing question route.
* Add a developer-only question-routing example suite under `inst/extdata/examples/developer/question-routing`.

# WMFM 1.1.6.13

* Added deterministic question-answer alignment diagnostics for research-question archetype, supplied profile, essential-concept coverage, answer placement, contradiction detection, and explanation-mode length suitability.
* Added focused offline robustness tests for linear, logistic, concise, standard, and detailed question-aware explanations.

## WMFM 1.1.6.010

- Extended question-aware individual-outcome and expected-response contracts to logistic and Poisson regression.
- Added deterministic response-scale comparisons for fitted probabilities and expected counts, with delta-method confidence intervals.
- Added model-family safeguards for binary outcomes, classification thresholds, expected counts, and future-count uncertainty.
- Expanded prediction-shaped research-question detection for probability, chance, and expected-count wording.
- Added focused offline tests for logistic and Poisson individual-outcome and profile-comparison routes.
- Repaired predictor-profile parsing so response-value clauses such as Y = 1 are not mistaken for predictor assignments.

## WMFM 1.1.6.008

- Added question-aware expected-response answers that lead with the fitted mean and its confidence interval.
- Added deterministic comparisons between two complete linear-model predictor profiles, including a confidence interval for the expected-response difference.
- Kept confidence intervals for means and comparisons distinct from individual prediction intervals.
- Added focused offline tests for expected-response, complete-comparison, and missing-profile behaviour.

## WMFM 1.1.6.006

- Added a question-aware individual-prediction route that places WMFM's deterministic prediction and prediction interval before general model interpretation.
- Added an explicit prompt-ordering contract so a coefficient summary alone cannot satisfy an individual-prediction research question.
- Kept incomplete predictor profiles as follow-up cases rather than silently substituting average or reference values.
- Added a hidden Course developer example with portable path names and focused offline tests for prediction-first ordering.
## WMFM 1.1.6.004

- Completed the deterministic research-question objective contract with seven explicit archetypes.
- Preserved individual-prediction classification when supplied profiles are incomplete while retaining deterministic follow-up requirements.
- Reused Stage 47 question routes and prediction payloads rather than duplicating specialised handling.
- Replaced separable logistic characterisation data so strict warning conversion remains stable.
- Exposed the resolved objective in developer UI and JSON diagnostics and covered linear, logistic, and Poisson models.

## WMFM 1.1.6.001

- Grouped overlapping comparison and reference-group deductions into one actionable student-facing revision message.
- Retained the complete separate scoring metrics in developer diagnostics.
- Added accessible positive and revision feedback panels with icons, borders, and text headings.
- Added focused regression tests for issue-family deduplication and feedback presentation.

## WMFM 1.1.5.014

- Rewrote student explanation feedback in concise, supportive, and actionable language.
- Renamed the feedback sections to What you did well and What you need to revise/improve.
- Removed generic overall-score loss wording and limited the student panel to the most useful strengths and revision priorities.
- Kept complete rubric evidence available in developer diagnostics and added focused feedback regression tests.

## WMFM 1.1.5.013

- Repaired the Stage 48.9 developer-example test to inspect the formula in the established example specification field.
- Preserved the developer-only Course explanation-grading example and its existing application behaviour.
- Added a focused regression note for the return-structure correction.

## WMFM 1.1.5.011

- Repaired fitted-mean calculations for both linear and generalised linear models.
- Preserved compatibility with observation-index calls while retaining user-defined covariate profiles.
- Narrowed a model-plot wording test so developer diagnostic controls elsewhere in the application do not cause a false failure.

## WMFM 1.1.5.009

- Replaced observation selection in the individual-prediction dialog with direct covariate entry.
- Added controlled broadcasting so singleton values are repeated while incompatible non-singleton lengths are rejected.
- Added a live preview of the prediction profiles and included supplied covariate values in inserted explanations.
- Added deterministic offline tests for numeric lists, factor values, broadcasting, validation, and dialog integration.

## WMFM 1.1.5.008

- Added a distinct `y-hat` insertion tool for individual predictions in the student explanation editor.
- Added linear-model prediction intervals and optional typical-value wording while keeping fitted-mean confidence intervals separate.
- Added model-aware logistic probability, odds, and log-odds predictions and Poisson count predictions with explicit interval limitations.
- Added deterministic offline tests for prediction scales, wording, intervals, and toolbar integration.

## WMFM 1.1.5.007

- Repaired the compact statistical toolbar CSS so `R/app-ui.R` parses during documentation generation.
- Preserved the intended serif font fallback while leaving insertion calculations and modal behaviour unchanged.

## WMFM 1.1.5.005

- Extended the student explanation toolbar across linear, binomial-logit, and Poisson-log models.
- Added model-appropriate odds ratios, expected-count ratios, confidence intervals, predicted probabilities, expected counts, and fitted values.
- Improved labels for common transformed terms and interactions so inserted results are easier for students to interpret.
- Kept fitted-result insertions deterministic and separate from user-specified follow-up prediction requests.
- Added offline tests covering model-family scales, transformed and interaction labels, and the expanded toolbar controls.

## WMFM 1.1.5.004

- Added an explicit Check my explanation action to the student writing workspace.
- Reused the deterministic WMFM grading path to provide a compact rubric score, strengths, and priorities for revision.
- Kept the formative feedback separate from the optional generated model explanation so checking an answer does not reveal the answer.
- Cleared stale feedback when the student edits the explanation or fits a different model.
- Added deterministic offline tests for feedback extraction, rendering, and UI integration.

## WMFM 1.1.5.003

- Added a student-authored explanation workspace before the optional generated explanation.
- Added model-aware coefficient and confidence-interval insertion controls that place exact sentence fragments at the editor cursor.
- Kept interpretation responsibility with the student by inserting results rather than complete explanatory claims.
- Rebuilt toolbar choices from the current fitted model and cleared student text when a new model is fitted.
- Added deterministic offline tests for result extraction, term formatting, and the editor UI.

## WMFM 1.1.5.002

- Separated deterministic model fitting from optional LLM explanation generation.
- Left the Model Explanation tab unpopulated until the student explicitly selects Explain this model.
- Cleared prior explanation text and provenance whenever a model is refitted or reset.
- Added focused tests for the no-automatic-LLM fit path and the explicit explanation request UI.
- Repaired a stale UI expectation so the test suite checks the new deliberate-request guidance.

## WMFM 1.1.3.026

- Repaired the Stage 47.9.2 end-to-end test to use the complete packaged Course fixture containing `Attend`.
- Repaired successful-run cleanup so the consumed change-set archive is removed when `runStage` installs it before invoking the runner.
## WMFM 1.1.3.024

- Repaired focused intelligent-question handling so specialised route responses replace, rather than precede, the ordinary fitted-model explanation.
- Added replacement-behaviour coverage for all twelve focused intelligent-question examples while preserving append behaviour for prediction and observation answers.
- Corrected grammatical wording in prediction-purpose and model-adequacy guidance.
## WMFM 1.1.3.023

- Added targeted handling for focused questions about model capability, analysis usefulness, unclear questions, unspecified results, alternative models, and causal proof claims.
- Made specialised intelligent-question responses replace the ordinary coefficient-by-coefficient explanation for non-model-answer follow-up routes.
- Strengthened causal safeguards for questions that ask whether a fitted association proves an improvement or other causal effect.
## WMFM 1.1.3.022

- Replaced the mixed intelligent-question evaluation examples with twelve focused questions about purpose, uncertainty, capability, interpretation, causality, diagnostics, and alternative models.
- Standardised the evaluation suite label as `intelligent_question_handling`.
- Removed the Stage 47.7 examples that duplicated earlier prediction, percentile, residual, and comparable-observation work.
## WMFM 1.1.3.021

- Added twelve developer-only packaged examples for qualitative LLM review of intelligent question handling.
- Covered unclear purpose, capability guidance, missing inputs, causal and diagnostic boundaries, comparable observations, conditional percentiles, and response-question mismatches.
- Used existing package data and removed the mistaken assertion-based developer routing suite.
- Removed stage identifiers from example names and used portable descriptive paths.
## WMFM 1.1.3.016

- Added fitted-model-specific example questions for unclear, unsupported, and capability-guidance requests.
- Grounded suggestions in the fitted response, predictors, representative numeric values, and observed factor levels.
- Passed the fitted model through research, Shiny follow-up, runModel, and prediction-enrichment routing without changing established route precedence.
- Added offline regression tests for generated examples and deterministic guidance responses.

## WMFM 1.1.3.014

- Preserved the mature comparable-observation and conditional-quantile classifier payloads before applying new Stage 47.5 text routing.
- Kept value-for-money questions on the existing model-answer pathway while retaining alternative-analysis guidance for conditional quantiles.
- Added focused offline regression tests for established follow-up precedence.

## WMFM 1.1.3.012

- Separated explicitly supplied predictor values from permissive predictor completion.
- Prevented a labelled value from being reused for a different omitted predictor.
- Asked specifically for omitted fitted-model predictors before presenting a prediction.
- Preserved established prediction payload metadata and isolated post-commit package building.

## WMFM 1.1.3.005

- Added deterministic routing for unclear, purpose-oriented, and introductory regression questions.
- Prevented routed research questions from receiving a conventional fitted-model explanation or unnecessary language-model call.
- Preserved existing deterministic statistical follow-up categories and added offline route and compatibility tests.
- Repaired follow-up routing so the established classifier remains explicit before the shared route is attached.

## WMFM 1.1.3.003

- Added a shared internal question-routing contract for research and follow-up questions while preserving the established bounded follow-up classifier.
- Wrapped existing prediction, residual, comparable-observation, unit-change, adjustment-comparison, conditional-quantile, and explanation-preference categories in stable high-level routes.
- Routed prediction-shaped research questions through the shared contract without removing established payload fields or deterministic results.
- Added offline table-driven characterisation tests for unusual questions and route-contract validation.
- Preserved existing classifier semantics in the route tests and derived missing-predictor guidance when legacy prediction payloads omit an explicit missing-predictor field.

## WMFM 1.1.3.001

- Audited the existing research-question and bounded follow-up pathways for intelligent handling of unusual, unclear, educational, and unsupported questions.
- Designed a shared question-routing contract that preserves the established deterministic prediction, residual, comparable-observation, unit-change, and safety machinery.
- Defined a staged implementation roadmap covering clarification, educational responses, missing information, alternative-analysis guidance, and model-specific capability suggestions.
- This audit-and-design stage does not change package behaviour.

## WMFM 1.1.2.005

- Prevented the factor-only beeswarm regression test from leaving Rplots.pdf in tests/testthat.
- Ran the graphics-dependent test with an explicit temporary PDF device and guaranteed device and file cleanup.
- Added runner cleanup before and after strict tests as a secondary safeguard for stale graphics artefacts.
- Left plotting behaviour unchanged and validated through the standard WMFM workflow.

## WMFM 1.1.2.004

- Added a Boxplot/Beeswarm selector for factor-only fitted-model plots.
- Halved the confidence-interval cap width for factor-only beeswarm plots so the fitted summaries obscure fewer observations.
- Increased beeswarm horizontal separation using cex = 1.5 while retaining centred fitted means and intervals.
- Added focused regression checks for the beeswarm spacing and interval-cap settings.
- Kept boxplots as the default display and retained focused UI and plotting tests.
- Validated through the standard WMFM document, test, check, build, and install workflow.

## WMFM 1.1.2.003

- Added a Boxplot/Beeswarm selector for factor-only fitted-model plots.
- Centred fitted means and confidence intervals within each beeswarm while preserving the existing side placement for boxplots.
- Corrected the beeswarm regression test to identify the PositionBeeswarm positioning layer used by geom_beeswarm().
- Kept boxplots as the default display and retained focused UI and plotting tests.
- Validated through the standard WMFM document, test, check, build, and install workflow.

## WMFM 1.1.1.43

- Reserve supported residual-ranking answers for WMFM deterministic output rather than asking the language model to reproduce ranked observations.
- Withhold ranked residual values from the language-model prompt and add a broader safety filter for most-unusual ranking prose.
- Add offline regression tests covering deterministic-only prompts and duplicate absolute-residual ranking removal.

## WMFM 1.1.1.41

- Remove duplicated language-model residual rankings before deterministic observation answers are appended.
- Report comparable observations on the original response scale when a recognised inverse transformation is available.
- Add asking-price guidance, improve deterministic wording, and remove internal stage labels from user-facing limitations.
- Record observation follow-up categories in evaluation summaries and migrate fully to the roxygen2 8 version field.
- Add offline regression tests for observation-answer cleanup, transformed responses, wording, and detected intent.

## WMFM 1.1.1.40

- Added explicit evaluation metadata to the six developer observation-question examples.
- Included developer examples with evaluation metadata in the public evaluation catalogue while keeping them hidden from classroom example listings.
- Preserved the original numbering of the existing classroom evaluation examples and appended the new observation suite.
- Read evaluation metadata directly from YAML specifications so catalogue construction does not load example datasets.
- Added offline tests for observation-suite discovery and numbering stability.

## WMFM 1.1.1.38

- Replaced stage-numbered observation-question example directories, specification files, display names and metadata keys with descriptive permanent names.
- Renamed the associated testthat file and test descriptions to follow the same permanent-name policy.
- Preserved classification, deterministic computation and classroom visibility behaviour unchanged.
- Validated the renamed fixtures through the standard offline test and package-check workflow.

## WMFM 1.1.1.34

- Added a dedicated comparable-observation panel to the Model Explanation tab.
- Showed resolved predictor settings, the observed-response summary, source rows, and similarity distances for verified nearest neighbours.
- Limited the responsive table to five rows while retaining the full selected-neighbour summary.
- Preserved the existing matching computation and deterministic answer, with explicit warnings for unsupported requests and bargain interpretations.
- Added offline tests for table values, display limits, scope warnings, and category isolation.

## WMFM 1.1.1.33

- Added deterministic student-visible answers for comparable-observation requests.
- Summarised the selected neighbours using their observed response range and median and listed verified nearest cases.
- Prevented the language model from inventing competing comparable cases, bargain thresholds, percentiles, predictions or residual rankings.
- Preserved the boundary that predictor similarity alone does not establish a bargain, unusual value or causal difference.
- Added deterministic prompt, answer, failure and append-once tests.

## WMFM 1.1.1.32

- Update the remaining observation-residual test expectation to reflect comparable-case routing for good-deal questions.
- Preserve separation between comparable-observation and residual-ranking questions.
- Preserve unsupported handling for explicit percentile and conditional-quantile requests.

## WMFM 1.1.1.029

- Add a dedicated deterministic table for existing-observation residual rankings on the Model Explanation tab.
- Display rank, observation label, source row, observed value, fitted value, raw residual, and ranking percentile.
- Show a clear scope message for unsupported model types without inventing a table.
- Preserve the ordinary linear-model scope and interpretation guardrails.

## WMFM 1.1.1.028

- Add a dedicated deterministic table for existing-observation residual rankings on the Model Explanation tab.
- Display rank, observation label, source row, observed value, fitted value, raw residual, and ranking percentile.
- Show a clear scope message for unsupported model types without inventing a table.
- Preserve the ordinary linear-model scope and interpretation guardrails.

## WMFM 1.1.1.027

- Add deterministic student-facing answers for existing-observation residual rankings.
- Report ranked observation labels, source rows, observed values, fitted values, and raw residuals from WMFM-computed results.
- Add calibrated failure wording for unsupported residual requests without inventing ranked observations.
- Preserve the ordinary linear-model scope and conditional-quantile boundary.

## WMFM 1.1.1.026

- Preserve observation names at the final residual-result boundary.
- Repair the repeated Stage 45.2 test failure by constructing the returned data frame without stripping residual names.
- Keep residual calculations, ranking order, row mapping, prompt behaviour, and statistical scope unchanged.

## WMFM 1.1.1.022

- Distinguish conditional-value questions from residual inspection before ordinary prediction handling.
- Classify specified-case good-deal and percentile questions as requiring a conditional distribution rather than an ordinary conditional-mean residual ranking.
- Add a deterministic explanation that quantile regression is deferred until the intended percentile is defined.
- Revise the Stage 45 context and add offline classification and prompt-guardrail tests.

## WMFM 1.1.1.020

- Added standalone fitted-mean calculations with confidence intervals for factor-only models.
- Retained explicit fitted-equation code for models containing continuous predictors.
- Disabled the separate all-coefficient confidence-interval section for newly created analysis recipes.
- Kept intervals for user-requested predictions and contrasts so exports reproduce the calculations students chose to perform.

## WMFM 1.1.1.019

- Replaced repeated ordered-factor conditionals in generated analyses with one named vector and one conversion loop.
- Added a concise explanation only when selected factor variables were originally ordered.
- Recorded ordered-factor provenance before WMFM converts selected factors to nominal factors.
- Limited generated conversion to ordered variables selected in the Factors bucket.

## WMFM 1.1.1.018

- Replaced repeated ordered-factor conditionals in generated analyses with one named vector and one conversion loop.
- Added a concise explanation only when selected factor variables were originally ordered.
- Recorded ordered-factor provenance before WMFM converts selected factors to nominal factors.
- Limited generated conversion to ordered variables selected in the Factors bucket.

## WMFM 1.1.1.017

- Updated the package-data download test to expect the preserved dataset name and data(mtcars) loading form.
- Compared treatment-contrast values without requiring unrelated matrix dimnames to match.
- Left the Stage 44.7.1 implementation unchanged.

## WMFM 1.1.1.015

- Made generated reproducible analyses executable without installing or loading WMFM.
- Added an explicit fitted-equation section constructed from coef(modelFit).
- Replaced the WMFM confidence-interval helper with visible coef(), vcov(), standard-error, and critical-value calculations.
- Added odds-ratio and expected-count-multiplier tables for supported generalised linear models.
- Replaced the WMFM model-plot call with standalone ggplot2 code based on observed, fitted, and residual values.
- Added offline tests that reject WMFM dependencies in generated core analyses.

## WMFM 1.1.1.014

- Corrected reproducible-analysis provenance for package-backed examples loaded through the example interface.
- Package examples such as Course now generate Quarto code that loads the original dataset from its package rather than bundling it as uploaded data.
- Preserved portable bundled-data downloads for examples that genuinely originate from files.
- Added offline tests for package-backed and file-backed example provenance.

## WMFM 1.1.1.012

- Added a user-facing download for the deterministic reproducible analysis document.
- Package data analyses download as a Quarto source file, while uploaded data analyses download as a ZIP containing the Quarto source and a portable CSV copy of the fitted data.
- Kept document generation separate from model fitting and avoided exposing temporary upload paths.
- Added offline tests for Quarto writing, uploaded-data packaging, and app integration.

## WMFM 1.1.1.011

- Added dynamic reproducible-analysis sections for completed predictions and contrasts.
- Added deterministic recipe update helpers that preserve existing model and data state while appending post-fit analyses.
- Rendered linear-model mean and individual predictions with the appropriate confidence or prediction interval and kept GLM predictions on the response scale.
- Restored Stage 44.2 recipe construction and app-state files to the tracked source tree so completed archives are self-contained.

## WMFM 1.1.1.010

- Added previously validated analysis-recipe integration files to version control.
- Added the generated documentation for the Stage 44.4 analysis-section renderers.
- Made the completed Stage 44 baseline self-contained without changing package behaviour.
- Validated with the full offline test and package-check workflow.

## WMFM 1.1.1.009

- Completed the Stage 44.4 reproducible analysis renderer for model summaries, ANOVA tables, confidence intervals, diagnostic plots, and substantive model plots.
- Corrected the core analysis-recipe test so its expected model-plot state matches the new enabled-by-default Stage 44.4 behaviour.
- Retained the exported modelConfidenceIntervals() helper and deterministic report-section settings introduced in Stage 44.4.
- Validated the repaired expectation with the full WMFM package workflow.

## WMFM 1.1.1.007

- Repaired the Stage 44.3 package installation workflow so the exact built tarball remains available after the build process exits.
- Build source packages in a stable project-local temporary directory and remove that directory only after installation succeeds.
- Re-ran the full package validation workflow without changing the Stage 44.3 Quarto rendering behaviour.

## WMFM 1.1.1.006

- Added deterministic Quarto rendering for package loading, data loading, data preparation, and model fitting.
- Generated student-facing code from the validated analysis recipe without using an LLM.
- Supported package datasets and uploaded CSV files while failing explicitly for upload formats whose portable metadata is not yet retained.
- Added offline tests for workflow order, data readers, derived variables, factor conversion, and supported model families.

## WMFM 1.1.1.005

- Repaired the Stage 44.2 runner NEWS update after validation by separating two accidentally joined R statements.
- Retained the package-safe analysis-recipe integration test introduced in the preceding repair.
- Preserved the Stage 44.2 analysis-recipe implementation without changing package behaviour.
- Completed the standard full package validation workflow and release steps.

## WMFM 1.1.1.001

- Define the Stage 44 architecture for deterministic generation of reproducible WMFM analysis documents.
- Establish an output-format-independent AnalysisRecipe captured after model fitting and updated by supported post-fit analyses.
- Select Quarto as the first renderer, with portable handling of package datasets and uploaded data and a staged implementation plan for the 1.1.1 development line.
- Record the architecture as a documentation-only decision stage with no package behaviour changes.

## WMFM 1.1.0.23

- Reserve numerical prediction follow-up answers for WMFM's deterministic renderer so the language model does not duplicate or alter verified results.
- Strengthen prediction prompts against recomputation, paraphrasing, speculative replacement answers, and uncertainty-type changes.
- Rename the active development roadmap context for Stages 43 to 46 and record Stage 46 as unusual or unsuitable research-question handling.

## WMFM 1.1.0.21

- Classified conditioned expected-value and qualitative expectation questions as deterministic prediction requests.
- Resolved conservative geographic factor aliases such as George River to fitted model levels such as GR.
- Routed expected-value requests through GLM extrapolation checks instead of effect-size or unsupported pathways.
- Added prompt and post-processing safeguards that prevent speculative predictions after extrapolation is blocked.
- Added offline regression tests for prediction intent, geographic factor resolution, and blocked-extrapolation explanations.
## WMFM 1.1.0.20

- Back-transformed linear-model predictions and confidence and prediction intervals when the response uses a recognised invertible transformation.
- Reported transformed-response predictions using the original response variable and scale while retaining model-scale values as diagnostic metadata.
- Updated deterministic and language-model follow-up controls so transformed predictions are not described as log-scale or other transformed quantities.
- Renamed stage-numbered prediction tests to behaviour-based filenames and descriptions.
- Added offline regression tests for original-scale transformed-response predictions and deterministic answer wording.
## WMFM 1.1.0.18

- Reused one source-variable restoration helper for transformed predictors across prediction and factor-comparison confidence interval pathways.
- Corrected model-matrix construction for comparisons involving terms such as log(carat).
- Added behaviour-named regression coverage for transformed predictors in factor-comparison weights.
- Validated through the standard WMFM full package workflow.

## WMFM 1.1.0.14

- Repaired deterministic linear-model prediction for transformed predictors fitted through local app formula environments.
- Bound source-variable prediction values into a safe child terms environment before calling predict.lm().
- Added regression coverage for the Diamonds log-log prediction workflow and source-variable terms resolution.
- Preserved standard predict.lm() estimates, confidence intervals, and prediction intervals.
- Validated through the standard WMFM full package workflow.

## WMFM 1.1.0.013

- Add `listWMFMEvaluationExamples()` for numbered, metadata-backed evaluation example discovery.
- Add `runWMFMEvaluationSuite()` with selection by number, exact name, regular expression, task type, or suite.
- Save per-example diagnostics JSON together with a run manifest, JSONL collection, and CSV summary.
- Display progress, elapsed time, and estimated time remaining while continuing safely after individual example failures.
- Add prediction evaluation metadata to the twelve Course, Oysters, Quakes, and Diamonds examples.
- Extend `runModel()` with an optional follow-up question for reusable non-Shiny evaluation workflows.

## WMFM 1.1.0.012

- Build linear-model prediction data from source variables when fitted terms use supported transformations such as log, log1p, or sqrt.
- Prevent unsupported or malformed transformed predictions from crashing the Shiny app by returning a deterministic needs-input payload.
- Replace generic people-or-cases interval wording with concise response-specific prediction and confidence-interval sentences.
- Preserve factor-adjusted Diamonds predictions using the supplied cut, color, and clarity levels.
- Add focused offline tests for transformed predictors, safe prediction failure, and student-facing interval wording.
  - Repair the focused wording assertion to expect the improved phrase used by the deterministic answer.

## WMFM 1.1.0.010

- Preserve the Stage 43.8 natural expected-value, factor-level, transformed-predictor, and plain-language prediction improvements.
- Replace example-specific binary-factor wording with predictor-driven matching so prediction helpers remain domain agnostic.
- Correct the threshold-safeguard test to call the existing follow-up prompt-control helper.
- Re-run the full offline validation workflow for the accumulated Stage 43.8 changes.

## WMFM 1.1.0.008

- Repair the Stage 43.6 prediction-example validation to use the exported listWMFMExamples() API.
- Retain the twelve loadable Course, Oysters, Quakes, and Diamonds prediction examples unchanged.
- Confirm the examples remain visible and loadable through the package example API.
- Run the complete package validation, archive, build, and installation workflow after the test repair.

## WMFM 1.1.0.006

- Run the complete package validation workflow before using the Stage 43 manual prediction-evaluation examples.
- Confirm the prediction implementation through strict tests and a zero-error, zero-warning, zero-note package check.
- Build and install the exact validated source package for the subsequent developer-mode manual evaluation.
- Record the forced-validation stage without changing the prediction engine or the labelled example prompts.

## WMFM 1.1.0.005

- Add a uniquely labelled manual prediction-evaluation set for the Course, Oysters, Quakes, and Diamonds examples.
- Cover explicit individual predictions, ambiguous personal or practical wording, and explicit mean or expected responses.
- Keep the prompts suitable for developer-mode JSON review without asserting fixed automated answers.
- Preserve Stage 44 for deterministic R code generation after prediction behaviour has been reviewed.

## WMFM 1.1.0.004

- Distinguish mean-response, individual-outcome, and ambiguous personal prediction questions.
- Report both confidence and prediction intervals for supported personal ordinary-linear-model questions.
- Prevent repeated explanation assembly from duplicating deterministic follow-up answers that contain both interval types.
- Preserve a development context for deterministic R code generation and residual-inspection work in Stages 44 and 45.
- Exclude local R history files and stage context notes from source-package builds.
- Continue the WMFM 1.1.0 development line using build-attempt version numbers.

## WMFM 1.1.0.003

- Distinguish mean-response, individual-outcome, and ambiguous personal prediction questions.
- Report both confidence and prediction intervals for supported personal ordinary-linear-model questions.
- Prevent repeated explanation assembly from duplicating deterministic follow-up answers that contain both interval types.
- Preserve a development context for deterministic R code generation and residual-inspection work in Stages 44 and 45.
- Exclude local R history files and stage context notes from source-package builds.
- Continue the WMFM 1.1.0 development line using build-attempt version numbers.





















## WMFM 1.0.4.005

- Added a final CRAN reviewer audit script for documentation, example, global-write, and package-availability checks.
- Removed the remaining triple-colon test call so the full checked source tree is clean for the reviewer audit.
- Validated the audit before and after roxygen documentation regeneration as part of the standard stage workflow.

## WMFM 1.0.4.004

- Replaced the package-data scan so WMFM no longer uses installed.packages() in package code.
- Added deterministic tests for detecting installed package dataset metadata from temporary library directories.
- Added a CRAN preflight check to confirm the Stage 42 reviewer repair stream remains release-ready.

## WMFM 1.0.4.003

- Repaired the Stage 42.2.1 provider-profile save observer so the matched-profile flag is assigned explicitly before status messages are built.
- Removed the CRAN check note about no visible binding for global variable matched in registerChatProviderObservers.
- Kept the repair narrowly scoped to the provider-configuration observer and retained the Stage 42.2 CRAN-audit changes.
- Validated with CRAN reviewer greps, strict tests, and strict check.

## WMFM 1.0.4.001

- Addressed the first CRAN reviewer documentation slice by quoting the shiny package name in DESCRIPTION.
- Removed CRAN-facing examples for internal helpers and eliminated generated triple-colon documentation examples.
- Replaced remaining roxygen dontrun examples with interactive guards where examples should stay visible but not run during checks.
- Regenerated documentation and validated the package with the standard WMFM workflow.

## WMFM 1.0.3.030

- Removed the remaining provider-credential removal control from the legacy provider setup modal.
- Removed the corresponding server observer so the app no longer advertises API-key deletion in the provider settings workflow.
- Updated provider settings tests to assert that API-key replacement is available, while API-key removal is hidden from the normal user flow.


## WMFM 1.0.3.029

- Removed the visible Remove API key control from the provider edit modal.
- Kept API-key replacement through the existing password field: leaving it blank preserves the current credential, while entering a new value replaces it.
- Updated provider settings tests so API-key removal is not advertised in the main edit-provider flow.

## WMFM 1.0.3.028

- Reduced the provider registry plus and minus controls to a smaller 28px square size.
- Tightened the provider registry action strip so action controls sit closer to the table row height.
- Added stronger CSS specificity so Bootstrap button defaults do not make the controls visually oversized.
- Updated provider settings tests to assert the compact action-control dimensions.
## WMFM 1.0.3.027

- Reduced the provider registry plus and minus controls to a smaller 28px square size.
- Tightened the provider registry action strip so action controls sit closer to the table row height.
- Added stronger CSS specificity for provider action buttons so Bootstrap button defaults do not make them visually oversized.
- Updated provider settings tests to assert the compact action-control dimensions.

## WMFM 1.0.3.026

- Expanded the provider registry table and output container so the table fills the rounded settings panel.
- Kept provider columns evenly distributed across the available provider list width.
- Reduced the plus and minus provider action buttons to a consistent compact row-height size.
- Preserved the provider-object settings behaviour while improving the visual layout.
## WMFM 1.0.3.023

- Expanded the provider registry table so it fills the rounded settings panel.
- Integrated provider add and remove controls into the provider list footer.
- Applied consistent monospace sizing to the provider action buttons so plus and minus controls align visually.
- Preserved the provider-object settings behaviour while improving the visual layout.
## WMFM 1.0.3.022

- Normalised editWmfmConfig() return paths so they match getWmfmConfigPath() across platform-specific path aliases.
- Preserved the provider-object settings UI while fixing a config helper path consistency issue.
- Kept the repair limited to the Stage 41.11.3 path-normalisation failure.
## WMFM 1.0.3.018

- Repaired the provider settings developer-mode guard so developer controls are not present when developer mode UI is disabled.
- Updated editWmfmConfig() to accept an injectable editor function for deterministic offline tests.
- Replaced the config editor test's dependency on newer withr mocking helpers with a package-local editor stub.
- Preserved the Stage 41.10 provider registry UI polish and config path helper behavior.
## WMFM 1.0.3.016

- Added a confirmation dialog before removing provider objects from the Settings provider registry.
- Kept the existing safeguard that WMFM must retain at least one configured provider.
- Updated provider settings tests and design notes for the confirmed remove workflow.
- Validated by the standard WMFM full package workflow.
## WMFM 1.0.3.015

- Added an explicit Edit action for provider objects in the Settings provider registry.
- Reused the provider modal for both adding and editing provider profiles, with existing values pre-populated for edits.
- Updated provider settings tests to cover the edit action while keeping credentials out of the main UI.
- Validated by the standard WMFM full package workflow.
## WMFM 1.0.3.014

- Repaired Stage 41.7 provider profile resolution so legacy local configuration remains usable during migration.
- Allowed provider type identifiers such as claude to resolve the corresponding configured provider profile.
- Restored local config precedence for persisted Ollama URLs and models when the active profile does not supply those fields.
- Preserved the provider-object UI redesign while keeping legacy resolver behavior covered by existing tests.
- Validated by the standard WMFM stage workflow.

## WMFM 1.0.3.012

- Repaired Stage 41.6 provider settings tests so they match the provider-object Settings redesign.
- Updated expectations for the simplified active-provider status and provider registry controls.
- Removed obsolete assertions for the old inline Ollama-only settings layout.
- Preserved the Stage 41.6 implementation while restoring the standard WMFM validation workflow.
- Validated by the standard WMFM stage workflow.

## WMFM 1.0.3.008

- Added Stage 41.5 design notes for the provider-as-object Settings redesign.
- Defined the user-facing provider table, active-provider selector, and add/edit/delete modal workflow.
- Recorded that credentials must remain hidden and exposed only as provider status.
- Clarified that Stage 41.6 is the first implementation stage for the redesign.
- No package-code validation was required because this stage only adds design documentation.

## WMFM 1.0.3.007

- Updated README setup guidance for local desktop and deployed WMFM configuration.
- Documented Provider setup as the local desktop path for credential guidance and optional local credential entry.
- Documented usethis::edit_r_environ() for users who prefer standard R environment-variable setup.
- Clarified that deployed Shiny apps are administrator-managed and ordinary users may only choose approved providers or models.
- Updated README coverage tests for the revised setup guide.

## WMFM 1.0.3.006

- Repaired Stage 41.3 provider credential wording so existing provider-setting tests continue to match documented messages.
- Preserved the local desktop credential setup behavior and deployed-app administrator controls added in Stage 41.3.
- Kept Claude missing-credential guidance explicit about ANTHROPIC_API_KEY while mentioning the Provider setup modal.
- Validated through the standard WMFM stage workflow.

## WMFM 1.0.3.004

- Added Stage 41.2.1 provider setup policy helpers so WMFM can distinguish local desktop use from administrator-managed deployments.
- Moved provider credential guidance into a modal setup dialog rather than keeping API-key guidance front and centre in Settings.
- Blocked ordinary deployed-app users from saving provider configuration while preserving local desktop configuration editing.
- Recorded the Stage 41.2.1 implementation decision in the configuration design notes.
- Validated with the standard WMFM full package workflow.

## WMFM 1.0.3.001

- Added Stage 41.1 configuration design principles before changing provider setup code.
- Documented the single-user desktop and deployed Shiny configuration boundaries.
- Recorded security, simplicity, UI, documentation, and testing principles for later implementation stages.
- Skipped package validation because this stage only adds a design note plus the standard version and NEWS updates.

## WMFM 1.0.2.009

- Added a developer-mode metadata box beside the built-in example selector.
- Exposed example audience, model family, difficulty, teaching topic, developer purpose, installed path, and specification path for the selected example.
- Kept classroom mode unchanged by hiding the metadata box unless developer mode is unlocked.
- Added deterministic tests for developer example metadata formatting.
- Validated through the standard full WMFM package workflow.

## WMFM 1.0.2.008

- Add a Stage 40 manual validation checklist for the reorganised example library.
- Record the completed Stage 40 example-file reorganisation steps in the developer plan.
- Confirm that this documentation-only step does not require devtools document, tests, check, build, or install.

## WMFM 1.0.2.007

- Shortened the physically separated internal model-grid example path so package checks no longer report non-portable file names.
- Kept classroom examples at the top level while preserving grouped developer and test fixtures behind metadata-backed lookup.
- Removed the abandoned long `test-fixtures/model-grid` fixture location during installation.
- Validated by the standard WMFM full package workflow.

## WMFM 1.0.2.005

- Added a metadata-backed example detail listing for classroom and developer example-library views.
- Kept the existing example-name listing compatible by deriving it from the richer detail table.
- Added offline tests for metadata fields, developer-example hiding, and stable empty detail columns.
- Validated by the standard full WMFM package workflow.

## WMFM 1.0.2.004

- Prepared Stage 40.3 example loading for future nested example-folder reorganisation.
- Stored package-relative example paths and specification paths in internal example records.
- Updated example lookup so runExample can resolve examples by display name, directory, or specification stem without assuming every example is a direct child of inst/extdata/examples.
- Added regression coverage for nested example record paths before any physical file moves are attempted.

## WMFM 1.0.2.002

- Added an installed example metadata manifest that classifies classroom, developer, and test examples without moving example folders.
- Updated packaged example listing so release-mode choices use explicit audience metadata rather than only the test-name prefix.
- Kept developer and regression examples available when test examples are requested, preserving existing example lookup compatibility.
- Added offline tests for metadata-driven visibility and metadata override behaviour.
- Validated by the standard full WMFM package workflow because R code, tests, and installed example files changed.
## WMFM 1.0.2.001

- Documented the Stage 40.1 example-file reorganisation plan for separating classroom examples from developer and regression examples.
- Recorded the current example groups and a staged metadata-first implementation strategy before moving installed files.
- Preserved package behaviour for this documentation-only step; devtools document, tests, check, build, and install were intentionally skipped.

## WMFM 0.9.9.001

- Started Stage 38 CRAN hardening with beta-style internal build numbering for the 1.0.0 release-preparation stream.
- Moved the completed Stage 37 restart context into dev/Completed so active development contexts stay focused on current work.
- Added a separate future-development ideas context under dev for post-CRAN follow-up work.
- Validated by the standard WMFM stage workflow before committing this entry.

## WMFM 0.3.1.010

- Repair the adjustment-aware scaffold test so it rejects generated model-mechanics language without rejecting instruction text.
- Keep adjustment variables in the background while allowing high-level interaction caveats when a single adjusted estimate would be misleading.
- Keep the interaction wording invariants while allowing the prompt to contain negative guidance about model-structure wording.
- Preserve the existing adjustment governance and deterministic scoring behavior from Stage 37.
- Validated by the Stage 37.6.1 runner with strict tests and check.

## WMFM 0.3.1.008

- Centralized adjustment-aware LLM scoring policy text in reusable helpers.
- Kept scoring prompts aligned around restrained adjusted-for interpretation and forbidden adjustment-level narration.
- Added offline governance tests for the shared adjustment scoring policy helpers.

## WMFM 0.3.1.007

- Aligned deterministic scoring with adjustment-aware restraint for weak interactions involving adjustment variables.
- Allowed research-question-focused adjusted explanations to avoid adjustment-level numeric and cell-by-cell narration.
- Preserved ordinary no-adjustment scoring behavior with a regression test.

## WMFM 0.3.1.006

- Aligned deterministic scoring with adjustment-aware restraint for weak interactions involving adjustment variables.
- Allowed research-question-focused adjusted explanations to avoid adjustment-level numeric and cell-by-cell narration.
- Preserved ordinary no-adjustment scoring behavior with a regression test.

## WMFM 0.3.1.001

- Added adjustment-variable and primary-variable metadata to raw WMFM run records for downstream scoring.
- Forwarded example-spec adjustment metadata through runExample() into each run record.
- Added offline tests covering run-record metadata and example metadata forwarding.
- Preserved existing non-adjustment and follow-up scoring behavior.

## WMFM 0.3.0.007

- Stage 36.5 preserves follow-up scoring context when raw WMFM run records are rebuilt.
- Keeps follow-up prediction type, interval type, future-observation type, extrapolation metadata, and parameter-uncertainty metadata available after rebuilds.
- Adds a deterministic regression test for rebuildWmfmRunRecords with follow-up scoring context.
- Keeps Stage 36.4 developer scoring behaviour unchanged while protecting cached or rebuilt run objects.
- Validated by the standard WMFM stage workflow with deterministic offline tests and strict package check.

## WMFM 0.3.0.006

- Stage 36.4 keeps developer scoring comparison-structure metrics applicable for follow-up answers without factor predictors.
- Preserves numeric-only reference-group metrics as not applicable while allowing follow-up comparisonStructureClear to remain scored.
- Adds a deterministic developer-scoring regression test for follow-up comparison-structure display.
- Keeps Stage 36.3 LLM/fake-provider follow-up scoring behaviour unchanged.
- Validated by the standard WMFM stage workflow with deterministic offline tests and strict package check.

## WMFM 0.3.0.005

- Stage 36.3 extends LLM scoring prompt guidance for follow-up prediction and interval explanations.
- Maps follow-up scoring policy explicitly onto uncertaintyHandlingAppropriate, comparisonStructureClear, and fatalFlawDetected.
- Adds fake-provider tests confirming follow-up context reaches the LLM scoring prompt and cache key.
- Preserves deterministic follow-up scoring behaviour from Stage 36.2.1.
- Validated by the standard WMFM stage workflow with deterministic offline tests and strict package check.

## WMFM 0.3.0.004

- Stage 36.2.1 tightens deterministic scoring for follow-up prediction and interval explanations.
- Distinguishes fitted-mean confidence intervals from future-observation prediction intervals when follow-up context is supplied.
- Adds checks for blocked predictions, extrapolation warnings, Poisson future-count intervals, and logistic Bernoulli outcome framing.
- Preserves ordinary model-explanation scoring when no follow-up context is present.
- Validated by the standard WMFM stage workflow with deterministic offline tests and strict package check.

## WMFM 0.3.0.002

- Stage 36.1.1 repairs missing follow-up context defaults in WMFM run records.
- Ensures ordinary non-follow-up explanations keep scalar NA follow-up fields rather than zero-length NULL fields.
- Preserves the Stage 36.1 follow-up scoring metadata when a follow-up scoring context is supplied.
- Adds regression coverage that raw run records without follow-up context can still be coerced to data frames.
- Validated by the standard WMFM stage workflow with deterministic tests and strict package check.

## WMFM 0.2.9.055

- Stage 35.16.7 repairs a deterministic post-processing splice that could produce ungrammatical multiplicative conclusion sentences.
- Converts conclusion fragments such as an inserted conditional unit-change phrase into a complete student-facing sentence.
- Keeps the response-transformation and back-transformation explanation path unchanged while tightening final text cleanup.
- Adds regression coverage for the diamond-style spliced conclusion artefact while preserving numeric values.
- Validated by the standard WMFM stage workflow.

## WMFM 0.2.9.054

- Stage 35.16.6 polishes recurring student-facing explanation wording after the response-transformation work.
- Adds prompt guidance to avoid spaced percent signs, hyphenated multiplier phrases, and awkward research-question answer wording.
- Adds deterministic post-processing for 95% formatting, hyphenated multiplier phrases, direct research-question answer wording, and sentence capitalization after deterministic rewrites.
- Adds regression coverage for the diamond-style explanation wording artefacts while preserving numeric values.
- Validated by the standard WMFM stage workflow.

## WMFM 0.2.9.053

- Stage 35.16.5 prevents Markdown-escaped dollar signs from leaking into student-facing explanation text.
- Adds prompt guidance telling the model not to write escaped currency symbols such as backslash-dollar amounts.
- Adds deterministic post-processing so any literal escaped dollar signs are displayed as ordinary dollar signs without changing the numeric values.
- Adds regression coverage for escaped-dollar cleanup and debug-rule reporting.
- Validated by the standard WMFM stage workflow.

## WMFM 0.2.9.052

- Stage 35.16.5 prevents Markdown-escaped dollar signs from leaking into student-facing explanation text.
- Adds prompt guidance telling the model not to write escaped currency symbols such as backslash-dollar amounts.
- Adds deterministic post-processing so any literal escaped dollar signs are displayed as ordinary dollar signs without changing the numeric values.
- Adds regression coverage for escaped-dollar cleanup and debug-rule reporting.
- Validated by the standard WMFM stage workflow.

## WMFM 0.2.9.050

- Stage 35.16.4 synchronizes the formula left-hand side to the selected derived response variable whenever derived response metadata is available.
- Preserves the existing right-hand side while ensuring stale inline response expressions no longer control the fitted response.
- Keeps transformation metadata as the source of truth for response-scale interpretation and back-transformation.
- Adds deterministic regression coverage for stale left-hand sides and arbitrary derived response names.
- Validated by the standard WMFM stage workflow.

## WMFM 0.2.9.049

- Stage 35.16.3 repairs derived-response formula synchronization after response selection.
- Resynchronises the model formula when a user selects a stored derived response variable such as `logPrice`.
- Replaces matching inline left-hand-side transformations such as `log(price)` with the recorded derived variable name.
- Keeps existing derived-variable metadata connected to the fitted model and back-transformation payload.
- Adds an offline regression check for the response-selection observer.

## WMFM 0.2.9.048

- Stage 35.16.2 repairs response-transformation wording and interval formatting regressions.
- Allows prompt formatting to keep working when anchored baseline confidence interval bounds are unavailable.
- Omits unavailable interval bounds from prompt lines instead of failing validation.
- Repairs malformed unit-change text such as `Each an increase of one unit...` into natural phrasing such as `Each additional carat...`.
- Keeps the narrow-confidence-interval precision behavior introduced in Stage 35.16.

## WMFM 0.2.9.043

- Stage 35.16.1 repairs response-scale formatting after Stage 35.16.
- Allows prompt quantity formatting to handle missing confidence interval bounds without failing model-prompt construction.
- Fixes malformed each-increase wording cleanup so phrases such as "Each an increase of one unit" are rewritten for student-facing explanations.
- Keeps the response back-transformation and interval precision changes from Stage 35.16.


## WMFM 0.2.9.045

- Stage 35.15 keeps stored derived response variables synchronized with the model formula.
- Replaces a matching inline response transformation on the formula left-hand side with the selected derived response variable name.
- Preserves the existing right-hand side, so examples such as `log(price) ~ log(carat)` become `logPrice ~ log(carat)` after `logPrice` is selected.
- Keeps derived-response metadata connected to fitted models so later back-transformation logic can use the stored transformation record.
- Adds offline tests for formula substitution and non-matching formula preservation.

## WMFM 0.2.9.044

- Stage 35.14.1 polishes multiplicative wording for response back-transformation explanations.
- Steers original-response-scale multiplier phrasing away from awkward `multiplies by` wording and toward `is multiplied by` or `times as high` wording.
- Adds deterministic cleanup for malformed inserted fragments such as `meaning If ... is associated with`.
- Avoids prompting the LLM to state both multiplier and equivalent percentage-change wording unless percentages are specifically requested.
- Adds offline tests for the prompt guidance and post-processing cleanup.

## WMFM 0.2.9.042

- Stage 35.13 tightens response back-transformation prompt control for derived response variables.
- Keeps Both mode focused on original-response-scale fitted values and effects while retaining only brief model-scale context.
- Suppresses transformed-scale formatted quantity blocks when deterministic original-response-scale quantities are available.
- Adds prompt guidance to avoid expected-log-response and log-scale effect wording in student-facing explanations.
- Adds offline tests for Both and Original response-scale prompt behaviour.

## WMFM 0.2.9.041

- Stage 35.12 tightens response back-transformation prompt control for derived response variables.
- Keeps Both mode focused on original-response-scale fitted values and effects while retaining only brief model-scale context.
- Suppresses transformed-scale formatted quantity blocks when deterministic original-response-scale quantities are available.
- Adds prompt guidance to avoid expected-log-response and log-scale effect wording in student-facing explanations.
- Adds offline tests for Both and Original response-scale prompt behaviour.

## WMFM 0.2.9.040

- Stage 35.12 tightens response back-transformation prompt control for derived response variables.
- Keeps Both mode focused on original-response-scale fitted values and effects while retaining only brief model-scale context.
- Suppresses transformed-scale formatted quantity blocks when deterministic original-response-scale quantities are available.
- Adds prompt guidance to avoid expected-log-response and log-scale effect wording in student-facing explanations.
- Adds offline tests for Both and Original response-scale prompt behaviour.

## WMFM 0.2.9.039

- Stage 35.11 adds deterministic response back-transformation payloads for derived response variables.
- Supplies original-response-scale fitted values and safe multiplicative effects to the explanation prompt when an invertible response transformation is available.
- Respects the response-transformation mode selector so model-scale-only explanations do not include original-scale payloads.
- Keeps predictor-only transformations as metadata without treating them as response back-transformations.
- Adds offline tests for available, not-requested, and predictor-only response transformation paths.

## WMFM 0.2.9.038

- Stage 35.10 marks documented s20x package data sets as having data context on the Model tab.
- Treats s20x help files as built-in data context so package data sets display the green Provided status.
- Keeps uploaded-data context behaviour unchanged and preserves the existing data description modal for package data.

## WMFM 0.2.9.037

- Stage 35.9.20 removes the empty sortable title gap from the Model tab variable buckets.
- Hid the empty rank-list title element generated by the sortable widget so bucket contents sit directly under the custom headers.
- Preserved the existing bucket-header alignment and did not change modelling or transformation behaviour.

## WMFM 0.2.9.036

- Stage 35.9.19 tightens spacing inside the variable bucket containers on the Model tab.
- Reduced sortable bucket container padding so the variable, factor, and numeric headers sit closer to the top of their boxes.
- Preserved the existing bucket-header alignment and did not change modelling or transformation behaviour.

## WMFM 0.2.9.035

- Stage 35.9.18 tightens spacing inside the variable bucket containers on the Model tab.
- Reduced sortable bucket container padding so the variable, factor, and numeric headers sit closer to the top of their boxes.
- Preserved the existing bucket-header alignment and did not change modelling or transformation behaviour.

## WMFM 0.2.9.034

- Stage 35.9.17 tightens spacing inside the variable bucket containers on the Model tab.
- Reduced sortable bucket container padding so the variable, factor, and numeric headers sit closer to the top of their boxes.
- Preserved the existing bucket-header alignment and did not change modelling or transformation behaviour.

## WMFM 0.2.9.033

- Stage 35.9.16 fixes source-tree path lookups in tests so strict tests and R CMD check can run from different working directories.
- Added a test helper for locating project files without relying on brittle ../../ relative paths.
- Updated source-file and README guard tests to use the shared helper while keeping tests offline and deterministic.

Some older entries were reconstructed from completed-stage notes where exact historical build numbers were not recoverable from the available source archive. Reconstructed grouped sections use `.9000` version headings and describe feature areas rather than every individual build attempt.

## WMFM 0.2.9.031

- Stage 35.9.14 keeps the Model tab CSS source readable after converting escaped newlines to real source newlines.
- Repairs brittle UI tests so they check durable CSS selectors and properties rather than exact newline formatting.
- Preserves the compact variable-bucket and fit-control layout changes from the preceding UI polish work.
- Leaves model fitting, transformation handling, and public APIs unchanged.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.029

- Stage 35.9.12 compacts the Model tab so the formula box is easier to see on laptop screens.
- Reduces excess vertical padding above the Variables, Factors, and Numeric bucket headers while keeping their alignment intact.
- Reduces the optional follow-up accordion padding without changing its behaviour.
- Leaves model fitting, transformation handling, and public APIs unchanged.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.028

- Stage 35.9.11 tunes the vertical spacing above the Model tab variable bucket headers.
- Keeps the shared Variables, Factors, and Numeric bucket-header alignment introduced in Stage 35.9.10.
- Leaves variable bucket widths, button placement, response transformation controls, and data context controls unchanged.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.027

- Stage 35.9.10 aligns the Model tab variable bucket headers by giving Variables, Factors, and Numeric the same header wrapper.
- Keeps the Add variable button inside the Variables header while preventing it from shifting that header out of line with the other buckets.
- Updates the UI layout test to check the shared bucket-header structure rather than exact visual coordinates.
- Removes the stale stage-named UI test during installation if it is still present from earlier repairs.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.026

- Stage 35.9.9 relaxes the Model tab UI layout test so it checks durable controls rather than rendered text order.
- Removes brittle substring-window assertions for response transformation and interaction controls.
- Keeps the behavioural checks that the response transformation choices, interaction UI, add-variable button, and data-context status controls exist.
- No app behaviour or public API changes are introduced in this repair.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.022

- Stage 35.9.5 polishes the Model tab layout for derived variables, response-transformation controls, interactions, and data-context status.
- Shortens the data-context status labels to Provided and Not provided and keeps the status beside the edit button.
- Aligns the variable bucket headers and keeps the Add variable button separated from the Variables heading.
- Aligns the response-transformation and interactions controls so their headings and input boxes start on matching rows.
- Updates UI tests to check structural layout intent rather than brittle screenshot-specific CSS details.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.021

- Stage 35.9.4 polishes the Model tab layout for derived variables, response-transformation controls, interactions, and data-context status.
- Shortens the data-context status labels to Provided and Not provided and keeps the status beside the edit button.
- Aligns the variable bucket headers and keeps the Add variable button separated from the Variables heading.
- Aligns the response-transformation and interactions controls so their headings and input boxes start on matching rows.
- Updates UI tests to check structural layout intent rather than brittle screenshot-specific CSS details.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.019

- Stage 35.9.2 relaxes the data-context UI regression test so it checks structure rather than an exact CSS fragment.
- Keeps the test focused on the intended layout: the data-context button and status are rendered in the same inline control container.
- Avoids brittle expectations such as a required white-space CSS declaration, so later UI layout changes are less likely to break unrelated tests.
- No user-facing behavior changes are intended.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.017

- Stage 35.9 keeps the derived-variable teaching-summary UI test offline by disabling explanation generation for its model fixture.
- Updated the app-model-explanation UI test to fit the model, build the audit, and render the teaching summary without contacting a chat provider.
- Preserved normal runModel() behaviour by leaving explanation generation enabled by default for ordinary use.
- Reduced slow and CRAN-hostile test paths by avoiding unnecessary LLM prompt generation in this deterministic test.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.016

- Stage 35.8 keeps variable-transformation tests offline by allowing runModel() to skip explanation generation.
- Added a generateExplanation argument so deterministic tests can fit models, build audits, and inspect metadata without contacting a chat provider.
- Updated variable-transformation tests to disable explanation generation and added a guard test that fails if a chat provider is requested.
- Preserved normal runModel() behaviour by leaving explanation generation enabled by default for ordinary use.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.015

- Stage 35.7 moves the Add variable button into the Variables bucket header so derived-variable creation is colocated with the variable list.
- Shortens the response transformation selector labels and adds an info icon explaining the model-scale, original-scale, and both-scales options.
- Moves the response transformation selector up beside the interaction header to reduce unused vertical space on the Model tab.
- Places the data context status beside the data context button for a more compact response-selection row.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.014

- Stage 35.6 moves the Add derived variable button onto the same row as the Interactions optional header on the Model tab.
- Adds a response transformation handling selector with model-scale, original-scale, and both-scales options for later response back-transformation work.
- Stores the selected response transformation mode on fitted model metadata without changing prediction, confidence interval, or explanation calculations yet.
- Keeps predictor-derived-variable transformations distinct from response back-transformation handling.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.013

- Stage 35.5.1 repairs a stale no-transformation teaching-summary test expectation.
- Keeps the refined student-facing no-transformation wording introduced in Stage 35.5.
- Confirms that derived-variable evidence rows remain conditional on recorded derived-variable transformations.
- Preserves the metadata-only scope with no prediction, confidence interval, or automatic back-transformation behaviour changes.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.011

- Stage 35.4.5 repairs the derived-variable teaching-summary test regressions left by the previous repair.
- Restores the stable checklist shape for models that do not use derived variables while still showing a derived-variable row when transformation records are present.
- Suppresses expected perfect-fit warnings in the new derived-variable teaching-summary tests so strict warning-as-error validation remains focused on real regressions.
- Preserves the metadata-only scope with no prediction, confidence interval, explanation text, or automatic back-transformation behaviour changes.
- Validates with the standard WMFM stage workflow.

## WMFM 0.2.9.005

- Stage 35.3.1 repairs the derived-variable transformation helper wiring used by the deterministic explanation audit.
- Add the missing audit-table helper and variable-transformation prompt block so existing explanation-audit tests can run.
- Preserve the Stage 35.3 metadata-only scope with no prediction, confidence interval, explanation text, or automatic back-transformation behaviour changes.
- Validate through offline explanation-audit and variable-transformation tests plus the standard WMFM stage workflow.

## WMFM 0.2.9.003

- Stage 35.2 carries derived-variable transformation records from the creation registry into fitted model state.
- Add helpers that select formula-relevant transformation records and attach them to fitted models using a dedicated WMFM attribute.
- Extend runModel() and wmfmModel objects so command-line workflows can preserve the same transformation metadata used by the app.
- Keep the change metadata-only: no prediction, confidence interval, explanation, or automatic back-transformation behaviour is changed yet.
- Validate through offline transformation-registry tests and the standard WMFM stage workflow.

## WMFM 0.2.9.002

- Stage 35.1.1 repairs derived-variable transformation evaluation for the Stage 35.1 metadata registry.
- Add log10 and arithmetic operators to the safe derived-variable evaluation environment so recognised expressions can be evaluated before metadata is recorded.
- Preserve the conservative transformation metadata design introduced in Stage 35.1 without changing model fitting, prediction, confidence interval, or back-transformation behaviour.
- Validate through the existing offline variable-transformation tests and the standard WMFM stage workflow.

## WMFM 0.2.8.012

- Recorded the June 2026 branch audit: `backup_sync` and `backup-before-sync` are retained as recovery/archive branches, and `grading-scoring-revision` was audited and tagged as archived.
- Confirmed that no significant unmerged WMFM functionality was identified from the Stage 32 branch investigation.
- No merge or cherry-pick action is required for the audited historical branches.

- Complete the Stage 33 example-coupling close-out with low-risk documentation cleanup only.
- Replace remaining built-in-example wording in internal helper documentation with neutral outcome and predictor examples.
- Add a close-out note documenting the durable domain-agnostic regression coverage and final audit command.
- Preserve production interpretation behavior while keeping NEWS entries version-numbered and newest first.
- Validate by the standard WMFM stage workflow.


## WMFM 0.2.8.011

- Repair intercept-only research-question normalization after the domain-specific prompt cleanup.
- Treat sample data and data sample as generic sample-level wording before converting to relevant-setting language.
- Preserve setting-generic wording without reintroducing course-specific prompt rules.
- Validate the repair through the standard stage script workflow.

## WMFM 0.2.8.009

- Remove attendance-specific semantic factor matching from production prediction parsing.
- Keep follow-up prediction parsing based on explicit model variable names and fitted factor levels.
- Replace example-specific binomial documentation examples with generic response-level wording.
- Extend domain-agnostic regression coverage for prediction helpers and binomial notation helpers.

## WMFM 0.2.8.008

- Rebuild `NEWS.md` with a purpose section at the top.
- Normalize top-level entries to WMFM version-number headings rather than stage headings.
- Reorder package news from newest to oldest and group unrecoverable older stage history under reconstructed version sections.
- Preserve available historical change notes while documenting reconstruction limits.

## WMFM 0.2.8.007

- Replace course-specific equation-prompt examples with neutral symbolic examples.
- Keep the teaching data-context placeholder wording intact while avoiding new production coupling.
- Remove course-specific follow-up detection cues from production question handling.
- Support generic prediction requests written as variable-is-level conditions, such as what happens if group is B.
- Extend domain-agnostic regression coverage for prompt text and generic prediction wording.

## WMFM 0.2.8.003

- Rename the temporary coupling regression test to a permanent domain-agnostic behaviour test.
- Replace remaining domain-specific examples in production prompt and scoring-description text with generic examples.
- Generalize deterministic parser regression coverage so anti-coupling checks no longer depend on earthquake or diamond examples.
- Preserve built-in example content in example fixtures and focused example tests only.

## WMFM 0.2.8.002

- Remove example-specific production handling from selected follow-up classification and prediction helpers.
- Replace magnitude-specific unit-change cleanup with predictor-agnostic unit-change phrasing.
- Add regression tests for generic named-unit requests and model-level factor matching.
- Preserve example-specific wording in tests and example fixtures only.

## WMFM 0.2.7.9000

This section reconstructs Stage 31 and Stage 32 development history from the available package news. Exact build numbers for these entries were not recoverable from the source archive.

- Reworked the log-log polishing repair so production code uses only generic log-log wording patterns.
- Removed example-specific post-processing for particular variable names from the pending repair.
- Added generic coverage for raw log-scale estimate sentences, unsupported doubling examples, and coefficient-scale uncertainty leakage.
- Kept anchored fixed-unit follow-up wording while preserving percentage-change interpretation for log-log models.
- Refined log-log unit-change follow-up wording so fixed carat changes keep the reference point and use carat units.
- Tightened log-log explanation guidance to avoid raw coefficient estimates and unsupported doubling examples in student-facing text.
- Added post-processing coverage for model-estimate sentence variants seen in log-log diagnostics.
- Preserved interval dash formatting while keeping log-log uncertainty on the percentage-change scale.
- Allowed the log-log percentage-language post-processing rule to bypass numeric-token preservation while keeping the guard active for other rules.
- Fixed adjusted-estimate confidence interval rewrites so coefficient-scale wording can be converted to percentage-change wording.
- Strengthened log-log guidance so student-facing explanations use percentage-change interpretations.
- Added post-processing for recurring raw log-predictor and log-response coefficient wording.
- Added deterministic tests for percentage-change wording and log-scale leakage cleanup.
- Standardised compact confidence interval labels in student-facing post-processing.
- Rewrote additional log-scale mechanism wording toward proportional-change language.
- Expanded deterministic tests for compact interval labels and log-scale wording leakage.
- Updated adjustment and contrast text to prefer `95% confidence interval` over compact `95% CI` wording.
- Polished deterministic adjustment-comparison follow-up wording so student-facing answers no longer begin with a bare yes.
- Restated the adjusted-versus-weight-only conclusion in natural language before the caution about in-sample model comparison.
- Updated log-log tests to require improved adjustment-comparison wording and to keep technical diagnostics out of the appended student answer.
- Added a download button for the current student-facing Model plots view.
- Exported the selected observed-vs-fitted or residuals-vs-fitted plot as a deterministic PNG file.
- Reused the same plot helper so smoothing and density-aware point display are preserved in downloaded plots.
- Kept model-plot downloads separate from model explanations and avoided diagnostic or assumption-check wording.
- Added deterministic tests for download filenames, UI wiring, and server wiring.
- Added density-aware point transparency to student-facing model plots without adding new plot types.
- Kept the alpha choice automatic so students do not need to tune plotting parameters.
- Applied lighter points to larger datasets while preserving the existing red reference lines and blue smoother behaviour.
- Added concise student-facing wording that explains lighter points for larger datasets without diagnostic framing.
- Added deterministic tests for alpha thresholds, plot layer alpha values, and cautious wording.
- Added an optional blue smooth trend to linear-model observed-vs-fitted and residuals-vs-fitted model plots.
- Kept the smoother automatic, with no user control over the smoothing parameter.
- Drew plot layers in the order points, blue smoother, then red reference line so the reference remains visible.
- Kept the smoother unavailable for unsupported model families and safely ignored for GLM plots.
- Added deterministic tests for smoother layers, UI controls, and cautious student-facing wording.

## WMFM 0.2.6.9000

This section reconstructs Stage 30 development history from the available package news. Exact build numbers for these entries were not recoverable from the source archive.

- Styled the Model plots information control to match the existing provider-settings help control and open as a small modeless details panel.
- Kept the teaching note next to the Model plots heading instead of rendering it as a full-width visible block.
- Added deterministic UI tests for the Model plots information control classes and text.
- Replaced the Model plots hover-only information icon with an expandable information control so the teaching note is visible when clicked.
- Preserved line styling and developer-tab ordering changes.
- Added deterministic UI tests for Model plots information text.
- Added the Model plots teaching note as an information icon next to the tab heading.
- Made linear and Poisson reference lines thicker so they remain visible over the points.
- Used a dashed logistic trend curve on the observed-outcome versus predicted-probability plot.
- Moved the developer Scoring and Grading tab before Settings so developer tabs stay at the end.
- Moved the Model plots tab immediately after Model Explanation and kept the existing Plot tab next to it.
- Drew red reference lines after points for linear and Poisson model plots so the guide remains visible.
- Added a red logistic trend curve to the observed-outcome versus predicted-probability plot.
- Extended offline tests for tab ordering and plot-layer behavior.
- Added a short deterministic summary sentence above each Model plots figure.
- Reported the number of plotted observations and the fitted-value or residual scale used by the selected plot.
- Kept summary text student-facing and separate from diagnostic pass/fail language.
- Extended offline tests for the summary helper and new UI output binding.
- Hardened the Model plots tab for unsupported fitted model families so unavailable choices do not trigger plotting errors.
- Added model-aware plot metadata and ggplot labels based on the fitted response variable.
- Kept student-facing wording focused on visual summaries and missing structure rather than assumption checking.
- Extended offline tests for unsupported models and model-aware plot labels.
- Added a student-facing Model plots tab for fitted models.
- Added deterministic observed-vs-fitted and residuals-vs-fitted model-plot helpers.
- Supported lm, binomial logistic glm, and poisson glm model-plot data on appropriate fitted-value scales.
- Added short teaching notes that frame plots as visual summaries rather than assumption checks.
- Added offline tests for model-plot data, labels, residual types, and cautious UI language.

## WMFM 0.2.5.017

- Make the Provider settings information icon expandable/clickable by replacing the title-only tooltip with an inline details panel.
- Keep provider configuration guidance close to the Provider settings heading without showing the longer text permanently on the settings page.

## WMFM 0.2.5.016

- Move provider-setting guidance into an information tooltip beside the Provider settings heading so the settings page is less cluttered.
- Remove the redundant current-provider text and rely on the active provider selection box as the visible source of truth.
- Remove the Apply provider button so changing provider selection immediately updates and saves the non-secret provider preference.
- Show configuration guidance when a selected provider is not usable: Ollama uses a modal configuration prompt, while commercial providers use a warning notification when the required API key is missing.

## WMFM 0.2.5.015

- Restore password protection for the maintainer-only developer-mode toggle while preserving the local developer-mode preference after a successful unlock.
- Keep developer-mode unlock quiet by avoiding the previous success notification.
- Render explanation prompt diagnostics through the same accordion construction as the student-facing support panels.
- Remove the duplicate standalone diagnostics heading from the diagnostics panel content so the accordion heading provides the visual affordance.

## WMFM 0.2.5.012

- Repair `NEWS.md` so every top-level news section has a version-like heading that can be parsed by `R CMD check`.
- Keep the reconstructed pre-Stage 29 history in the package news without using non-version section titles.

## WMFM 0.2.5.011

- Persist developer-mode enabled/disabled state in the local WMFM config when the maintainer-only developer-mode UI is exposed.
- Persist provider preferences whenever the selected provider or non-secret provider settings change.
- Avoid Ollama model discovery when the active or preferred provider is not Ollama.
- Add the initial `NEWS.md` file reconstructed from completed stage notes and the Stage 29 workflow.

## WMFM 0.2.5.010

- Hide developer-mode controls unless `WMFM_SHOW_DEVELOPER_MODE=1` is set in the local R environment.
- Document developer-mode setup in `dev/developer-mode.md` rather than in the public-facing README.
- Add README guidance for configuring an AI provider before first use.
- Clarify that commercial API providers require paid API credits and API keys in `.Renviron`; a ChatGPT Plus subscription is not sufficient for OpenAI API use.
- Add startup guidance when no usable AI provider has been configured.
- Repair provider-config tests so blank options fall back to package defaults.

## WMFM 0.2.5.008

- Replace the developer-mode lock/unlock buttons with a compact slider-style toggle.
- Make the developer toggle visually distinct when on or off, without showing a checkbox tick.
- Update tests to target the custom toggle markup rather than the previous Shiny `checkboxInput()` implementation.
- Continue separating provider settings from developer-mode state.

## WMFM 0.2.5.006

- Introduce the first version of the developer-mode toggle UI.
- Keep developer mode behind a local opt-in path for maintainers.
- Remove the unlocked developer-mode notification that became redundant once the toggle showed state directly.
- Repair tests for the new red/green toggle styling and startup observer wiring.

## WMFM 0.2.5.004

- Correct the Stage 29 build-number recovery path so subsequent Stage 29 work resumes from the intended `0.2.5.xxx` sequence.

## WMFM 0.2.5.003

- Add `scripts/checkRStringEscapes.R`, a fast preflight scanner for suspicious R string escapes in source and tests.
- Add offline tests for the string-escape scanner.
- Update generated stage runners so the escape scan runs before the slower documentation, test, and check workflow.
- Change the runner workflow so failed build attempts still consume the next `0.2.5.xxx` build number.

## WMFM 0.2.5.001

- Polish UI details that were not specific to log-log modelling.
- Make the optional follow-up placeholder shorter and visually lighter.
- Make explanation prompt diagnostics look and behave like the other accordion sections.
- Begin provider-preference and developer-mode persistence work.
- Harden Ollama discovery so failures are handled gracefully and tests do not require a real Ollama service.
- Rename lasting provider test files to remove stage numbers from durable test names.

## WMFM 0.2.4.9000

This section reconstructs earlier development history from completed-stage notes. It is intentionally grouped by feature area rather than by exact release number.

- Add and refine log-log model support, including power-law interpretation and Diamonds II, Diamonds III, and Diamonds IV examples.
- Improve log-log plotting and explanatory guidance for transformed predictors and responses.
- Add deterministic support for adjustment-variable follow-up questions, adjustment comparisons, and follow-up scaffolding.
- Build the structured follow-up-question architecture for predictions, clarification, bounded inputs, and model-aware parsing.
- Add deterministic linear-model and GLM follow-up prediction support.
- Add support for unit-change questions and natural-language parsing of requested predictor changes.
- Add GLM extrapolation policy, diagnostics, and follow-up framing repairs for logistic and Poisson models.
- Add adjustment-variable model specification, prompt payloads, and explanation behaviour.
- Harden adjustment-variable regression handling and interaction guardrails.
- Inventory and progressively refactor app-server responsibilities toward smaller server helper modules and thinner orchestration in the main app server.
- Add diagnostic reports and planning notes for explanation and scoring development.
- Continue GLM explanation work and logistic interaction prompt payload repairs.
- Improve confidence-interval and explanation payload handling for model-specific outputs.
- Improve answer selection, explanation cleanup, and prompt validation.
- Add prompt input audits and prompt/explanation integration refinements.
- Add teaching-summary construction, data contracts, and validation checklists.
- Add a developer-mode feedback system for scoring and explanation diagnostics.
- Define the explanation-audit contract and audit inventory.
- Reorganize package source files into feature-oriented modules.
- Improve data-context handling, loading progress feedback, UI cleanup, and pedagogical stability planning.
