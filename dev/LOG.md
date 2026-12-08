# WMFM development log

Newest entries first. Earlier history is in `NEWS.md`, the git log and the stage notes in `dev/Completed/`.

## 2026-12-08 (twenty-first session): scripted acceptance testing

- James asked for less manual acceptance testing: script the explanation scenarios through the existing API, keep only what needs a browser manual, and fix the A11/A12 order. No package code, dependencies or architecture changes; all of it under `dev/acceptance/` (build-ignored).
- **Harness** (`acceptance-harness.R`, `acceptance-scenarios.R`): `runAcceptance()` drives the real app server with `shiny::testServer()` (load example, set model and questions, Fit, Generate), so the explanation is the one the app shows. `runModel()` was not used because it labels the data "Debug data" in the prompt instead of the app's "<Example> example". 18 scenarios (A1-A10, A7b, AF1, B1-B3, C1-C3); base-R expected values (t intervals for lm; Wald on the link scale for GLMs; delta method for a difference of expected counts); per-scenario results saved as they finish, resumable, `rerun` for single scenarios; `dryRun = TRUE` needs no language model. HTML report: questions, what to look for, expected vs WMFM values, reference values, the explanation with its numbers marked, flags for criterion 6, routing and the prompt; `assessment.csv` for James's verdicts.
- **Every scenario now sets the follow-up question.** Loading Course also loads its own follow-up (Test = 10), which stays when only the research question is retyped, so A2-A10 in the old checklist would have answered it as well.
- **Launcher** (`launch-prefilled-app.R`): the unchanged `appUI()`/`appServer()` in a thin wrapper that chooses the example, presses Load, types the questions (again if the app's own update overwrites them) and presses Fit (and Generate if asked). Checked in headless Chrome with no provider: all steps ran and the fitted coefficients reached the browser.
- Checks without a language model: dry run of all 18 scenarios, with WMFM's numbers agreeing with base R in all 14 that have a computed answer; no credential stops the run before any scenario; a stand-in provider (scratch test only) exercised Generate, saving and the report.
- Checklist rewritten in two parts. M2 (formerly A11/A12) downloads the script before the refit that clears the contrast. OpenAI removed as an option (its adapter is still "future"). For James to decide: WMFM's own appended answers say "using Attend = Yes, Test = 15", which criterion 6 treats as a failure (unchanged since before 1.2.0).

## 2026-12-08 (twentieth session): win-builder results, Stage 50.4, version 1.1.6.64

- Win-builder for 1.1.6.63: Status OK on R-devel (install 50 s, check 456 s, tests 164 s) and R-release 4.6.2 (install 48 s, check 503 s, tests 149 s); CRAN incoming feasibility OK with no notes. James considers the Windows check time resolved.
- Downloaded the win-builder logs (check, install, example and test output) and the mac-builder check and build logs into `dev/release-1.2.0-checks/` before they expire, with the local 1.1.6.58 `--as-cran` logs from R 4.6.1 and 4.5.3.
- 50.4 (1.1.6.64): the example output on both win-builder flavours showed six `bitwXor()` warnings. `makeWmfmDeterministicCategoryColors()` started its hash at 2166136261, above `.Machine$integer.max`, so every category except the missing-value label got `NA`. Also in 1.1.4; nothing in the package calls the function, but its example printed the warnings in every check. Replaced with a polynomial hash in exact double arithmetic; new `test-plot-category-colours.R`. The 1.1.6.59-63 NEWS entries were out of order; reordered.
- New `dev/release-1.2.0-readiness.md`, which keeps development-build checks apart from checks of the final 1.2.0 tarball (not started). Draft `cran-comments.md` (build-ignored), to be completed from the final tarball's checks. Reverse dependencies on CRAN: none.
- Full suite at 1.1.6.64: 5,057 passed, 0 failed, 3 skipped.

## 2026-12-08 (nineteenth session): CRAN 1.2.0 preparation, Stage 50.1-50.3, versions 1.1.6.56-63

- James's release brief (drafted with ChatGPT): prepare 1.2.0 for CRAN; no new features; no CRAN submission without approval; decisions below.
- **Stocktake (read-only):** CRAN has 1.1.4, published 2026-07-23; its tarball matches commit 0af9825 exactly (8d63205 has the same tree). CRAN results for 1.1.4: OK on all 13 flavours, check times 68-569 s. Since 1.1.4: 55 commits, dependencies and R >= 4.1.0 unchanged, one new export (`removeWmfmConfigCredential()`), `runModel()` gains two arguments at the end. No API breaks; behaviour changes are the formula/derived-variable checks, aliased-model rejection, deployment detection and the cache key. Local `--as-cran` of 1.1.6.55: OK, tests 128 s against 40 s for 1.1.4 on the same machine. 15 test files that drive the server with `testServer()` took 68 of 127 s.
- **Decisions (James):** `skip_on_cran()` for the whole-server tests, keeping one smoke test; win-builder and mac-builder allowed; target 18 December, else January; config folder stays in `~/.wmfm` for now; tag 0af9825 as `v1.1.4` (done, pushed); `v1.2.0` after CRAN accepts; extend CI to Windows and macOS if simple.
- **50.1:** `withAppTestServer(expr, onCran = FALSE)` calls `skip_on_cran()`; "a bundled example loads and fits" keeps `onCran = TRUE`. CRAN-style tests 60 s. CI: a 3-OS matrix for `devtools::test()`; the docs check and `R CMD check` stay on Ubuntu.
- **50.2:** 1.2.0 NEWS entry grouped by area for users; README Getting started; Description now mentions students' own explanations, deterministic answers and the script. NEWS still parses with `tools:::.build_news_db_from_package_NEWS_md()`.
- **50.3:** worked out the checklist's expected numbers in base R, then ran WMFM's deterministic answers without a language model. They agreed where WMFM answered, but the dry run found problems, each fixed as its own build:
  - 1.1.6.59: "What is the average <response> for ...?" was not read as asking for a fitted value, so every predictor was reported missing.
  - 1.1.6.60: a pass/success question with no cutoff dropped the request for the rule when a prediction could be made, and the route's example always said "a mark". The request now follows the answer and uses the response's name and range (`buildOutcomeThresholdRequest()`); a cutoff the objective reads counts as supplied.
  - 1.1.6.61: the GLM "Computed with stats::predict(...)" note reached student answers (also in 1.1.4); it is now `payload$computationNote`.
  - 1.1.6.62: since Stage 49, 16 bundled examples' general research questions (Oysters, Quakes, Diamonds, Mtcars) asked the student for predictor values, because "expected", "average" or "predict" made them requests for a fitted value. Fixed for "differ/different", "tend to", "how does ... change", "as X increases" and "can we predict ... (no values, not about the asker)". A first attempt put "tend to" in the effect pattern, which moved 18 correctly routed questions to a different archetype; it was narrowed to the expected-response fallback, so only the 16 broken questions change. "compare with" now splits comparisons. New `test-example-research-questions.R` routes every bundled example's research question (skipped on CRAN).
  - 1.1.6.63: "related to" was not relationship wording.
- Checks: `--as-cran` OK on R 4.6.1 (3 min 24 s) and R 4.5.3 (3 min 30 s) for 1.1.6.58; full suite at 1.1.6.63: 5,052 expectations, 3 skipped. Win-builder (devel, release) and mac-builder uploads of 1.1.6.63.
- Known limitations recorded in the checklist: follow-up prediction wording (unchanged since 1.1.4), predictor names must be used, odds questions, comparison wording.

## 2026-12-08 (eighteenth session): CI derivation panel decision closed

- Pushed 1.1.6.55; CI passed (as it did for 1.1.6.54).
- Closed the last open decision (L2). Commit 1181d58 dropped the old all-at-once CI derivation panel, and commit 7127d21 (same day, 9 April 2026) deliberately replaced it with the drill-down design still in the Confidence intervals tab: a row selector ("Explain one interval"), a collapsed teaching note and a collapsed variance-covariance matrix. The deleted `renderModelConfidenceIntervalDetailsUi()` belonged to the old design. James agreed to close it; no code change, so no version bump.

## 2026-12-07 (seventeenth session): question edits after a fit, version 1.1.6.55

- Pushed 1.1.6.54.
- **Fix:** the questions were routed only in the `fit_btn` observer, so editing them afterwards left the model's route/objective/follow-up payload (and the script's predictions) on the old questions while the Model Explanation tab showed the new text.
- New `R/model-question-apply.R`: `attachResearchQuestionToModel()`, `buildModelFollowupPayload()`, `attachFollowupQuestionToModel()`, `applyModelQuestions()` (also returns the prompt diagnostics) and `modelQuestionsChanged()`. The fit observer and `runModel()` both use them, replacing two copies of the six-step follow-up pipeline. The model now also carries `wmfm_research_question_raw` (the unescaped text) for comparison.
- `registerFitModelObservers()` has a debounced (800 ms) observer on both question inputs. If a model is fitted and the questions differ from the model's, it re-applies them to the same fit, replaces the recipe's question predictions (`replaceAnalysisRecipeQuestionPredictions()`), clears the explanation, provenance, audit, tutor and message, and calls `modelFit()` with the updated model.
- `modelFit()` changing used to reset contrasts and the student's written explanation. Each fit now gets a `wmfm_fit_token` (`rv$modelFitCount`), and those two observers reset only when the token changes, so a question edit keeps them and a refit still clears them.
- New `test-app-server-question-edits.R`: helper tests plus `testServer` flows (`session$elapse()` for the debounce): research edit, follow-up edit, unchanged question, refit still resets.
- Full suite passes (4,951 expectations, 3 skipped on Windows; developer-mode variable unset).

## 2026-12-07 (sixteenth session): full explanations for prediction research questions, version 1.1.6.54

- Pushed 1.1.6.53; CI passed.
- James ran the course example on the Mac with the research question "If I attend class regularly and I get a good mark in the test, then will I get a good mark in the final exam?" and got only "I cannot calculate the requested result yet. Please provide Test." He expected a full explanation (effects with CIs, R-squared) ending with a prediction for a stated test mark and its prediction interval. Not a regression from the review work: the 747f6d3 code gives the same output. The behaviour came from Stage 47.3.1 (1ce3fcd: short-circuit for needs-input research questions) and 4b7bde8 (a successful research-question answer replaced the LLM explanation).
- James asked that nothing be specific to this question or data set; the programme must be general.
- **Assembly:** `researchQuestionRoutesWithFullExplanation()` adds `needs_input` and `needs_clarification` to the routes that get the LLM explanation. `prependDeterministicResearchQuestionAnswer()` became `addDeterministicResearchQuestionAnswer()`: it keeps the explanation, appends the deterministic answer (with any assumptions) only if the LLM text does not already contain the fitted value (`explanationMentionsNumber()`), and appends the missing-value request when the question still needs input. Out-of-scope, alternative-analysis, analysis-purpose and statistical-education routes still give only their deterministic response.
- **Contract:** the question-aware prompt block now asks for the full explanation first and the answer in a final paragraph, and lists assumed values (`buildAssumedPredictorValuesInstruction()`). `lmToExplanationPrompt()` no longer adds the follow-up prediction blocks when the active payload is the research-question prediction already in the contract: they told the LLM not to state the prediction.
- **Values in words:** `extractQualitativeNumericPredictionValue()` (upper quartile / lower quartile / median); fractions, "out of", percentages (`convertPercentToPredictorScale()`; the largest observed value is the assumed maximum unless the scale is 0-1 or 0-100) and ranges (midpoint, at James's suggestion). Assumptions travel as the `wmfmAssumedPredictorValues` attribute of the parsed values and become `assumedPredictorValues` on the lm and GLM prediction payloads. Removed the `vaguePersonalOutcome` block in `buildResearchQuestionObjective()`, which discarded a resolved profile whenever the question said "do well".
- **Generality:** replaced the block that only handled a predictor called `test` with one that works for every numeric predictor; the "attend/non-attend" contrast check now uses the factor's own name; "exam" removed from the threshold pattern; yes/no factors recognise "I/we/students <verb>" and "don't/never <verb>" (the "attend class" pattern is gone); "my/our <noun>" counts as an individual subject in the objective, research-prediction and route patterns. Prompt text still uses course examples as illustrations (`prompt-core.R`, `prompt-explanationSkeleton.R`); those are style examples for the LLM, not parsing rules.
- **Missing values:** `buildMissingPredictorRequest()` asks in plain words, with ranges, factor groups and an example wording the parser accepts (tested).
- QRoute 01 example now expects `model_answer`. Updated tests that asserted the old replace/short-circuit behaviour; new `test-question-described-values.R` (made-up data set with different names).
- **Found, not fixed:** the research question is only routed at fit time. Editing it afterwards changes `rv$researchQuestion` (shown on the Model Explanation tab) but not the model's route/objective, so "Generate explanation" explains the old question under the new heading until "Fit model" is pressed again.
- Full suite passes (4,923 expectations, 3 skipped on Windows; developer-mode variable unset).

## 2026-12-07 (fifteenth session): predictions and contrasts in the script, version 1.1.6.53

- Pushed 1.1.6.52; CI passed (the first green run since 1.1.6.41).
- James asked for the predictions and contrasts to be added to the downloaded script (the open L3 decision).
- **Predictions:** after a fit, `addAnalysisRecipeQuestionPredictions()` records the research-question prediction (`buildResearchQuestionPredictionPayload()`) and the follow-up prediction, but only when the app computed them (`status == "ok"`). The data frame uses `completedPredictorValues`, which are keyed by data column (a `log(x)` predictor is stored as `x`), so `predict()` works on the script's `modelFit`. `lm`: confidence interval, plus prediction interval for individual-outcome questions, then back-transformed with `analysisRecipeInverseExpression()` (it writes the same inverse as `backTransformResponseValues()`). GLM: link-scale interval with `qnorm`, transformed with `linkinv` or `exp` for odds, which matches the app. A GLM future-outcome interval is not reproduced, and the script says so.
- **Contrasts:** `computeOneContrastText()` records each computed contrast with `buildAnalysisRecipeContrastCode()`, which writes out `computeFactorOnlyContrast()` step by step: weights × `model.matrix()`, `vcov` or `sandwich::vcovHC`, t or normal critical value, then the ratio line for log/logit GLMs and log/log10 `lm` responses. Identical code is not added twice.
- `renderAnalysisRecipeDataFrameLines()` replaces the old one-row helper: it writes factors with their level sets, backquotes non-syntactic names and adds `check.names = FALSE`.
- New `test-analysis-recipe-predictions-contrasts.R`: runs the generated code and compares it with the app's numbers (log-response `lm`, Poisson, sandwich contrasts), plus an app-server flow test. The test that the GLM chunk uses `type = "response"` now checks for the link scale. I also rendered a whole script and ran it with `knitr::purl()`.
- Full suite passes (4,883 expectations, 3 skipped on Windows; run with `WMFM_SHOW_DEVELOPER_MODE` unset). R CMD check 0/0/0.

## 2026-12-07 (fourteenth session): CI fix, version 1.1.6.52

- Pushed 1.1.6.51. GitHub Actions had failed on every push since 1.1.6.41 on one test: `test-provider-settings.R` expected the "Developer diagnostics" panel, which `appUI()` renders only when `WMFM_SHOW_DEVELOPER_MODE` is set. It is set on this machine, so local runs passed. The test now sets the variable with `withr::local_envvar()`, and a new test checks the panel is absent when the variable is unset.
- Full suite run with the variable unset, as on CI: 4,845 expectations pass, 3 skipped on Windows.

## 2026-12-07 (thirteenth session): L7, version 1.1.6.51

- Pushed 1.1.6.50.
- **L7:** `plotModelPlot()` adds the blue smoother only when `hasEnoughFittedValuesForSmoother()` finds at least 10 distinct fitted values (rounded to 8 significant figures), and names `method = "loess", formula = y ~ x` as the script already did. That also removes the "`geom_smooth()` using method = 'loess'" message that every plot printed (it filled the test logs). The script's smoother code moved to `renderAnalysisRecipeSmootherLines()`, which emits the same rule as an `if` in the script; the observed-versus-fitted chain now adds the smoother after the chain instead of inside it. New `test-model-plot-smoother.R` (it runs the generated script lines and compares them with the app's decision).
- Full suite passes (4,843 expectations, 3 skipped on Windows); the test log no longer contains any loess messages. R CMD check gives 0/0/0.
- That completes the 2026-12-07 review. Open decisions for James are in STATUS (recipe predictions/contrasts; CI derivation panel).

## 2026-12-07 (twelfth session): L5 and L6, version 1.1.6.50

- Pushed 1.1.6.48 and 1.1.6.49.
- **L5 (1.1.6.50):** moved the formula TeX out of the observer into `buildModelFormulaTex()` (new `app-server-formula-helpers.R`) and dropped `HTML()`. Names and levels go through `formatModelFormulaTexText()`, which wraps them in `\text{}` and removes backslashes, braces and dollar signs. Found while testing: any column name with an underscore broke MathJax (`exam_mark_i` is a double subscript), and a factor with a non-syntactic name was treated as numeric because `term.labels` keeps the backticks. New `test-app-server-formula-helpers.R`.
- Full suite passes (4,830 expectations, 3 skipped on Windows). R CMD check gives 0/0/0.
- **L6:** findings (see the review). `.git` is 188 MB on disk although git counts only about 17 MB of objects (about 4,000 loose objects, never packed). There are 341 Dropbox "conflicted copy" files inside `.git` (38 MB): 316 copies of `index` and 25 reflog copies, none of them refs, so git ignores them. `.git/worktrees/wmfm-pr-docs` points at a Mac path, so `git worktree prune` must not be run from Windows. With James's agreement I deleted the 341 conflict copies and the untracked `stage49.8.14.2_completed.zip`, and ran `git gc`: `.git` went from 188 MB to 7.4 MB (11,489 objects in 2 packs, 5.8 MB), and `git fsck` is clean. Run `git gc` only when the repository isn't open on another computer, because Dropbox syncs the rewritten packs. The tracked `dev/` (223 files, 7.6 MB) and `reports/` (35 files, 246 KB) are small, and `dev/Completed` is documented as useful background, so I left them.

## 2026-12-07 (eleventh session): L3 and L4, versions 1.1.6.48 and 1.1.6.49

- Pushed 1.1.6.46 and 1.1.6.47.
- **L3 (1.1.6.48):** went through the 17 test-only functions one by one (details in the review). Wired in two, deleted the superseded ones with their tests, kept the two analysis-recipe functions for a decision. A scratch script that lists top-level functions nothing in `R/` refers to found two more unused objects (`removeExpressionWhitespace`, left over from L2, and `typeLmEquations`); now the only entries are the two recipe functions, S3 methods and `%||%`.
- Full suite passes (4,816 expectations; fewer because the deleted code's tests went with it). R CMD check is run once for 1.1.6.48 and 1.1.6.49 together.
- **L4 (1.1.6.49):** removed the unused assignments. The three the review singled out were not lost features (details in the review). The review's `lmToPrompt()` entries were false positives. `codetools::checkUsage()` reports dozens of unused locals in the prompt builders, because it can't see `glue()` references; a scratch scan that drops variables named inside `{...}` in a string literal (using `getParseText()`, since `getParseData()` abbreviates long strings) now reports none. Also reworded two remaining "This stage …" messages that students could see (M6 missed them because they say "This stage" without a number).
- Full suite passes (4,816 expectations, 3 skipped on Windows). R CMD check gives 0/0/0 (covering 1.1.6.48 too).

## 2026-12-07 (tenth session): L1 and L2, versions 1.1.6.46 and 1.1.6.47

- Pushed 1.1.6.45.
- **L1 (1.1.6.46):** confirmed the two scoring prompt builders in `scoring-llm.R` and `prompt-score.R` were identical (deparsed bodies compared), and removed the `scoring-llm.R` copies so prompt building stays in the `prompt-*` layer. New `test-no-duplicate-definitions.R` parses every `R/` file and fails on any top-level name defined twice; there were no others.
- **L2 (1.1.6.47):** re-checked each of the 13 functions with a whole-word search of `R/`, `tests/`, `inst/`, `scripts/` and `NAMESPACE`: each appeared only at its definition. Removed them with their roxygen blocks, using parse positions (a scratch script) rather than hand edits; `utils-copyTestOutput.R` became empty and was deleted. `NAMESPACE` did not change. One finding: `renderModelConfidenceIntervalDetailsUi()` was the renderer for the CI tab's derivation panel (coefficient variances, variance-covariance matrix, how each interval is built), which commit 1181d58 (April 2026, "Improve GLM scale handling and base-level clarity in CI tab") dropped from the server. It may have been dropped by accident; the CI builder still records the derivation `details` that it showed.
- Full suite passes (4,886 expectations, 3 skipped on Windows). R CMD check gives 0/0/0.

## 2026-12-07 (ninth session): M7, version 1.1.6.45

- Pushed 1.1.6.44 (M5 and M6 shared one build; James asked that each repair get its own build number from now on).
- **M7:** `isWmfmDeployedApp()` treated `CI=true` as deployed, so GitHub Actions ran the deployed branch while local tests ran the desktop one, and any non-empty `RSTUDIO_PRODUCT` also counted. The logic is now in `wmfmDeploymentSignal()`, which returns the decision and the signal behind it: `WMFM_DEPLOYED_APP`, then the `wmfm.deployed_app` option, then `SHINY_PORT`, `SHINY_SERVER_VERSION`, `RSTUDIO_PRODUCT`/`POSIT_PRODUCT` equal to `CONNECT`, and `R_CONFIG_ACTIVE` of `rsconnect` or `shinyapps`. I did not confirm from Posit's documentation which variables RStudio Desktop and Workbench set; the narrower `CONNECT` check makes that question moot.
- `runWMFMApp()` writes the decision to the console via `wmfmDeploymentStartupMessage()`. Interactive desktop sessions get nothing; a non-interactive session not detected as deployed is told to set `WMFM_DEPLOYED_APP=1`. README tells administrators to set it explicitly.
- New `test-deployment-detection.R`.
- Full suite passes (4,885 expectations, 3 skipped on Windows). R CMD check gives 0/0/0.

## 2026-12-07 (eighth session): M5 and M6, version 1.1.6.44

- Pushed 1.1.6.43.
- **M5:** `runModel()` now saves and restores `wmfm.ollama_base_url` with `on.exit()`. The option is read by `getChatProvider()` inside the call, so scoping it is enough. `runWMFMApp()` can't use `on.exit()`, because the app runs after it returns (when the app object is printed), so `makeAppOllamaOptionOnStart()` builds an `onStart` hook that sets the option and registers `shiny::onStop()` to restore it. New `test-ollama-option-scope.R`.
- **M6:** reworded the six messages that named stages (expected comparisons, GLM prediction, prediction-interval policy, question route) and renamed the `reasonDetail` code `stage23.7_supports_only_ordinary_lm_prediction_intervals`. Renamed `test-stage36-*`, `test-stage37-*` (two) and `test-stage48.9-*` after their behaviour and removed "Stage N" from about 50 test descriptions. Left the developer-scoring fixture folder names alone.
- R CMD check (which runs the full suite) gives 0/0/0.

## 2026-12-07 (seventh session): M3 and M4, version 1.1.6.43

- Pushed 1.1.6.42.
- **M3:** the remove-key button was taken out deliberately in 1.0.3.030 (commit 4c4bef4, "API-key removal is hidden from the normal user flow"), so I left the UI alone. I fixed the README instead (replace a key by double-clicking the provider; remove it with `WMFM::removeWmfmConfigCredential()`) and exported that function. It was dead code (L2).
- **M4:** the real blocker was the character whitelist in `parseSingleAssignment()`, as well as the missing functions: it refused `<`, `>`, `!`, `&`, `|`, `==` and quotes. It is replaced by `checkDerivedVariableExpression()`, which walks the parsed expression, as `parseWmfmFormulaText()` does. `wmfmDerivedVariableFunctions()` is the single list used by both the check and `makeSafeEvalEnv()`. `mean`, `sd`, `median`, `min`, `max` and `sum` default to `na.rm = TRUE`.
- Also found and fixed: a data column named like a function (for example `log`) replaced that function in the evaluation environment. The functions now live in a parent environment. The downloaded analysis script ran derived variables through `with(analysisData, ...)`, where `data` is `utils::data`, so `t = 1:nrow(data)` failed. It also had no `na.rm`. `renderDerivedVariableScriptRhs()` rewrites the expression to match the app, and a test compares script and app values.
- New `test-derived-variable-safety.R`. Full suite passes (4,855 expectations). R CMD check gives 0/0/0.

## 2026-12-07 (sixth session): H5 finished, H6, M11, M12, version 1.1.6.42

- Pushed 1.1.6.41.
- **H5:** new flow files `test-app-server-flows-model-page.R` (summary, equations, plots, contrasts, response choice, derived variables, data context, follow-up question, startup, developer mode), `-student-explanation.R` (checking and inserting into a student's explanation), `-settings.R` (save checks, deployed-app blocking, Ollama-only discovery, example adjustment variables) and `-providers.R` (add, edit and remove provider profiles; API keys stored but never shown; the last provider can't be removed; deployed apps block all of it). Developer scoring is a flow in `test-app-developer-scoring-grading.R`, with `insertTab`/`removeTab` mocked in the `shiny` namespace.
- Deleted 11 source-text test files and converted the source-text tests in 9 more. UI tests now check `renderedAppUi()` (HTML), so attributes are written as `id="x"`, not `inputId = "x"`. The remaining source readers are deliberate static checks.
- `withAppTestServer()` now flushes once before the test body. Without this, `ignoreInit = TRUE` observers treat the first value a test sets as their initial value. That made the first click in several tests do nothing while the test still passed. `localWmfmAppTestEnv()` also records dialogs (`state$modals`; `appTestModal()`).
- **H6 (found by the tests):** unlocking developer mode saved `developerModeEnabled: true` to the config, so later sessions, including other users on a deployed server, started unlocked. Now every session starts locked. `resolveDeveloperModePreference()` and `saveDeveloperModePreference()` are removed, and the config field is no longer recognised.
- **M11 (found by the tests):** a contrast on an untransformed `lm` response crashed the session (`NULL %in% ...` inside `if`).
- **M12:** formula auto-building compared a possibly `NULL` formula box with `==`. Probably not reachable from a browser.
- Not bugs, but worth knowing: ellmer's `params(think = "low")` stores `think` under `extra_args`. Selecting a provider auto-saves the non-secret config, even when the "Save" button would refuse for missing credentials.
- Full suite passes (4,767 expectations). R CMD check gives 0/0/0.

## 2026-12-07 (fifth session): M9 and H5, version 1.1.6.41

- Pushed 1.1.6.40.
- **M9:** added `.null = ""` to all 45 remaining `glue()` calls (inserted using parser positions, then checked that every file still parses). `test-glue-null-safety.R` fails if a new call leaves it out.
- **H5:** added `helper-app-server.R` and `test-app-server-flows.R`. The helper isolates config and environment variables, records notifications (mocked through `.package = "WMFM"`, which reaches the imported `showNotification`), and replaces `getChatProvider()` with a fake LLM that records prompts. `withAppTestServer()` detaches `shiny` afterwards, because `testServer()` attaches it and that masks `runExample()`. The flows cover CSV and `.rda` upload, fitting, formula injection, unfittable and aliased models, separation warnings, ordered-factor baselines, explanation requests and editing the data context, explanation-before-fit, example loading and the analysis download. Deleted four source-text tests that the flows replace (fit-model, data, explanation and formula observers).
- **Found by the new tests (M10):** the `.rda` upload branch did not clear `rv$loadedExample`. All three load paths now share `useLoadedData()`.
- Logged L7: the residual plot's loess smoother warns for factor-only models.
- Full suite passes, and R CMD check gives 0/0/0.

## 2026-12-07 (fourth session): H4 and M8, version 1.1.6.40

- Pushed 1.1.6.39.
- **H4:** new `getWmfmChatIdentity()`, `buildWmfmLlmCacheKey()`, `getWmfmLlmCacheValue()` and `setWmfmLlmCacheValue()` in `utils-llm.R`. Keys are `kind|hash(prompt, provider/model)`. The cache keeps at most 500 entries (`wmfm.llm_cache_max_entries`), evicting the oldest first; the insertion order is stored under the hidden name `.wmfmKeyOrder`. All three cache users moved over: `lmExplanation()` (now builds the prompt first and caches only the normalised LLM text, rebuilding the deterministic parts on every call), `lmEquations()` (and an unreachable `ProviderOpenAI` branch removed), and LLM scoring. `buildLmExplanationCacheKey()` and `buildWmfmLlmScoringCacheKey()` were removed. The cache tests were rewritten to check behaviour: an edited data context and a switched provider each give a fresh response.
- **Found while doing H4 (M9 in the review):** with a data context but no dataset name, `glue()` returned `character(0)` and the whole model summary dropped out of the explanation prompt. No current caller does that, but the two `glue()` calls in `lmToExplanationPrompt()` now use `.null = ""`. 46 other `glue()` calls remain.
- **M8:** `fitWmfmModel()` rejects a model with `NA` coefficients, using `buildAliasedCoefficientsMessage()` (it names the terms and explains the two usual causes). None of the 33 examples is affected.
- Full suite passes, and R CMD check gives 0/0/0.

## 2026-12-07 (third session): M2 and H3, version 1.1.6.39

- Pushed 1.1.6.38.
- **M2:** `writeWmfmConfigFile()` writes the config with umask `077`, then sets mode `0600` (directory `0700`). All four writers use it. `editWmfmConfig()` no longer pre-creates the directory with default permissions. The tests skip the mode checks on Windows, so they are only exercised on CI (Ubuntu).
- **H3:** new `fitWmfmModel()` (`R/model-fit.R`) is the single fitting path for the app observer and `runModel()`. It never signals: it returns `ok`/`error`/`warnings`/`notes`. Rules: bucket factors plus character and ordered predictors go through `coerceWmfmFactor()`; `validateResponseVar()` is applied; lm 2-level factor responses are recoded 0/1 (returned as a note). It fits in an environment that binds the prepared data as `data`, so `model$call` is `lm(formula = y ~ x, data = data)` and `eval(model$call$data, environment(formula(model)))` still works.
- `runModel()` gains `factorVariables` and `adjustmentVariables`. It stops with the shared error text and re-signals fit warnings. `runExample()` and the evaluation suite now pass the example's `adjustmentVariables`; these were already in the run record and used for scoring, but the explanation was generated without them.
- Fixed along the way: a logical logistic response was accepted by `validateResponseVar()` and then rejected by the app. Removed five now-unreachable message helpers (`buildLogistic*Message`, `buildPoissonResponseWarningMessage`).
- Behaviour change: `runModel()` now rejects non-integer or negative Poisson responses, as the app already did. All 33 bundled examples still fit cleanly through `fitWmfmModel()`.
- Found and logged as M8 in the review: aliased coefficients (`NA`) make `buildModelExplanationAudit()` fail.
- Rechecked the real observer with `testServer()`. Full suite passes, and R CMD check gives 0/0/0.

## 2026-12-07 (later): review fixes, version 1.1.6.38

- **C1:** added `parseWmfmFormulaText()` (`R/model-formula-validation.R`). It parses with `str2lang()` and allows only data columns, numeric/logical constants, `~ + - * / : ^ ( %in%` and `I log log10 log2 log1p exp expm1 sqrt abs asin factor poly`. Used by `checkFormula()` and the fit observer, which passes its own environment so `model$call$data` still resolves. Also used for developer scoring. `substituteDerivedResponseInFormula()` now uses `str2lang()` too, because it was a second evaluation path. `runModel()` was left alone, because its callers already run R.
- **H1:** added `runWmfmModelFit()` plus `buildModelFitErrorMessage()`/`buildModelFitWarningMessage()`. Errors become notifications instead of ending the session. Warnings (separation, non-convergence, non-integer Poisson counts collapsed to one line) are shown with `duration = NULL`.
- **H2:** `coerceWmfmFactor()` keeps `levels(value)`. The analysis-recipe renderer now writes `factor(x, ordered = FALSE)`.
- **M1:** `.gitignore` uses `/build/` instead of `build*`, and `*.sh` is removed. The 177 `man/build*.Rd` pages and three `scripts/*.sh` files are now committed.
- Replaced one source-text assertion (`"Formula OK."` in `app-server-fit-model.R`) with a behavioural one.
- Checked against the real observer with `shiny::testServer()`: injection rejected and not run, one-level factor handled without ending the session, normal fit works. This needs `showNotification` mocked in `parent.env(asNamespace("WMFM"))` (the package imports it) and `researchQuestion` set (fitting requires one). Full suite passes, and R CMD check gives 0/0/0.

## 2026-12-07

- Added `CLAUDE.md` (commands, architecture, testing rules, staged workflow) and listed it in `.Rbuildignore`. Without that, CI's `error_on = "note"` check would fail on it.
- Fixed the README developer-mode instructions: `wmfm::` → `WMFM::`, and removed a stray closing quote in the `.Renviron` example.
- Replaced the README test assertion that developer mode is *not* documented, which had failed since the developer-mode section was added. The new test checks that the developer-mode instructions use runnable code.
- Started `STATUS.md` and this log, because the work spans machines and sessions.
- Full code review. Ran the tests, `R CMD check`, dead/duplicate-code analysis, `codetools` usage checks and a nested-observer scan, and read the security-sensitive and model-fitting code closely. Findings and priorities are in `dev/code-review-2026-12-07.md`. The most serious is formula code injection in deployed apps (C1).
