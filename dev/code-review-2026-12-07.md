# WMFM code review — 7 December 2026

Version reviewed: 1.1.6.37 (`master` at `d4f754a`). 214 R files, 61,400 lines, 1,015 top-level functions; 227 test files, 24,300 lines.

## How the review was done

61k lines is too much to read line by line in one pass, so the review combined whole-package tools with close reading of the parts where a bug costs the most:

- Ran the full test suite (4,787 passed, 1 failed; the failure is fixed, see below) and `R CMD check` (clean apart from a NOTE for `CLAUDE.md`, fixed).
- Parsed every file to find duplicated definitions, dead functions and functions only the tests call.
- Ran `codetools::checkUsage()` over the namespace for values that are computed and then never used.
- Walked the syntax tree for Shiny observers created inside other reactive contexts (none found).
- Searched for common R faults (`1:length()`, `<<-`, `T`/`F`, global `options()`, swallowed errors, `suppressWarnings()` around model fits).
- Read closely: every place user text is parsed or evaluated, the eval sandbox, developer-mode authentication, credential storage, the explanation cache, the model-fitting paths in the app and in `runModel()`, and how the Shiny server is tested.
- Checked behaviour by running code where a finding depended on it (each "Confirmed" below was reproduced).

## What is in good shape

- `R CMD check` is clean and the test suite is large and fast (about 50 s).
- The classic R mistakes are almost absent: no `1:length()` loops, no `<<-`, no `T`/`F`, no `browser()`, no hard-coded machine paths in `R/`.
- Derived variables are evaluated in a sandbox whose parent is `emptyenv()`, which is the right design.
- The developer-mode password is stored as a `sodium` (scrypt) hash, never in plain text.
- LLM contrast text is HTML-escaped before display.
- No Shiny observer is created inside another observer or render function.
- Spot check of the statistics: the logistic mean CI from `computeMeanCi()` matches the link-scale Wald interval exactly.

## Fixed in this session

1. **README developer-mode instructions.** `wmfm::makeDeveloperModePasswordHash()` → `WMFM::…` (package names are case-sensitive, so the old line would not run), and removed the stray second closing quote from the `WMFM_DEVELOPER_MODE_PASSWORD_HASH` example.
2. **Failing test.** `test-readme-provider-setup.R` asserted that the README does *not* mention `WMFM_SHOW_DEVELOPER_MODE`. That became wrong when the developer-mode section was added on purpose. It now checks that the developer-mode instructions use runnable code, which also guards item 1.
3. **`STATUS.md` and `LOG.md`** added in `dev/`.
4. **`CLAUDE.md` added to `.Rbuildignore`**, because CI treats any NOTE as a failure.

## Findings, most serious first

### Critical

**C1. Any user of a deployed app can run arbitrary R code on the server.** Confirmed. **Fixed in 1.1.6.38** (`parseWmfmFormulaText()`; `runModel()` deliberately left alone, since its callers can already run R).
`checkFormula()` in [app-server-fit-model.R:40](../R/app-server-fit-model.R#L40) calls `as.formula(input$formula_text)` on free text. `as.formula()` given a string *evaluates* it, and `output$formula_status` is reactive, so this happens on every keystroke. Typing `{system("…"); y ~ x}` runs `system()`. Separately, the only check is `all.vars()`, which looks at variable names and not function calls. So `y ~ x + I(system("…"))` passes validation and `lm()` evaluates the call (line 168). On a deployed server this exposes `ANTHROPIC_API_KEY` and everything else the R process can reach. Locally it does not matter, because the user can already run R.
*Fix:* parse with `str2lang()` (which does not evaluate). Walk the expression and allow only symbols that are data columns, numeric constants, `~ + - * / : ^ (` and a short list of functions (`I`, `log`, `log10`, `log1p`, `sqrt`, `exp`, perhaps `poly`). Build the formula from the checked expression with `environment = emptyenv()` plus a safe env for evaluation. Use the same validator in `runModel()`. Add a test with an injection payload.

### High

**H1. A model-fitting error ends the student's session.** Confirmed. **Fixed in 1.1.6.38** (`runWmfmModelFit()`).
`lm()`/`glm()` in the fit observer ([app-server-fit-model.R:168](../R/app-server-fit-model.R#L168), 213, 219) have no `tryCatch`. Ordinary data problems raise uncaught errors inside `observeEvent`, which disconnects the Shiny session. An example is a factor with one level ("contrasts can be applied only to factors with 2 or more levels").
Warnings are not shown either. `glm.fit: fitted probabilities numerically 0 or 1 occurred` (perfect separation) and non-convergence go only to the server console, although they are exactly what a student needs to see.
*Fix:* wrap the fit in `withCallingHandlers(tryCatch(...))`. Show errors with `showNotification()` and return, and collect warnings and show them next to the model output.

**H2. Ordered factors get the wrong baseline in the app.** Confirmed. **Fixed in 1.1.6.38**, in the downloaded analysis script too.
`coerceWmfmFactor()` ([model-factor-coercion.R:15](../R/model-factor-coercion.R#L15)) converts an ordered factor with `factor(as.character(value))`, which re-sorts the levels alphabetically. For `lo < mid < hi` the baseline becomes `hi` and the coefficients are `glo` and `gmid`. Diamond `cut`/`color`/`clarity` and many teaching datasets are ordered factors.
*Fix:* `factor(value, levels = levels(value), ordered = FALSE)`. Add a test with a non-alphabetical ordered factor.

**H3. `runModel()` and the app fit models differently, so evaluations do not measure what students see.** Confirmed. **Fixed in 1.1.6.39** (`fitWmfmModel()`; `runExample()` and the evaluation suite now also pass adjustment variables).
The app has its own fitting code ([app-server-fit-model.R](../R/app-server-fit-model.R)) and `runModel()` has another ([api-runModel.R:199](../R/api-runModel.R#L199) onwards). They already differ:
- For ordered factors, `runModel()` keeps polynomial contrasts (`g.L`, `g.Q`), while the app uses treatment contrasts (with the H2 bug).
- The app honours the Factors bucket (numeric columns treated as factors). `runModel()` converts only character columns.
- `runModel()` always sets `wmfm_adjustment_variables` to `character(0)` (line 289), so adjustment behaviour cannot be evaluated from the command line.

The whole evaluation/scoring framework (`runExample()`, `score()`, `grade()`, `stability()`) goes through `runModel()`, so its results describe a different code path from the app.
*Fix:* one `fitWmfmModel(data, formula, modelType, factorVars, adjustmentVariables, ...)` that returns the model plus messages and warnings, called by both. The app then only turns the messages into notifications.

**H4. The explanation cache can return an explanation for a different context.** Confirmed by reading. **Fixed in 1.1.6.40** (`buildWmfmLlmCacheKey()`, for explanations, equations and scoring; 500-entry limit).
`buildLmExplanationCacheKey()` ([model-lm-explanation.R:149](../R/model-lm-explanation.R#L149)) builds the key by hand from the formula, coefficients, anchors, questions and adjustment variables. The prompt also uses the dataset documentation/data context and dataset name, and the result depends on the provider and model. None of those are in the key, so:
- editing the data context and regenerating returns the old explanation;
- switching from Ollama to Claude returns the Ollama text.

The key also includes a hand-maintained `policyVersion = "stage20.13-v1"`, so whenever the prompt changes someone has to remember to bump it. The cache (`.env_cache`, [utils-llm.R:22](../R/utils-llm.R#L22)) is package-level, shared by every session on a deployed server, and never pruned.
*Fix:* do what `scoring-llm.R` already does: key on `rlang::hash(prompt)` plus the provider and model ID. Build the prompt first, because it is deterministic and cheap. Put a size limit on the cache.

**H5. The Shiny server has no behavioural tests.** **Fixed in 1.1.6.41 and 1.1.6.42.** Five `test-app-server-flows*.R` files drive the real `appServer` (helpers in `helper-app-server.R`). They cover data loading, fitting, the model page, contrasts, the student's own explanation, provider settings, developer mode and developer scoring. Tests of the UI now check the rendered page (`renderedAppUi()`), not `app-ui.R`. The only tests still reading source are deliberate static checks: string escapes, domain-agnostic wording, the README and the `glue()` guard. The new tests found H6, M11 and M12.
No test uses `shiny::testServer()` or `shinytest2`. The `test-app-server-*-observers.R` files and 26 test files in all (88 calls) read the R *source text* and check that particular lines exist, for example `expect_match(fitText, "rv$analysisRecipe = buildAnalysisRecipeFromFit")`. These tests:
- can't detect broken behaviour (C1, H1 and H2 all pass them);
- fail on harmless refactors;
- skip silently under `R CMD check`, where there is no source tree.

There are also three separate copies of the source-file finder (`helper-package-source.R`, `helper-project-files.R` and a local one in `test-app-server-fit-model-observers.R`).
*Fix:* add `testServer(appServer, { session$setInputs(...) })` tests for the main flows: load data → fit → equations → explanation request with a dummy provider → contrast → download. Then remove the source-text assertions they replace.

**H6. Unlocking developer mode once unlocked it for every later session.** Found by the new server tests, confirmed. **Fixed in 1.1.6.42.**
After a correct password, the app called `saveDeveloperModePreference(TRUE)`, which wrote `developerModeEnabled: true` to the user config file. At startup, `resolveDeveloperModePreference()` read it back, so every later session started unlocked without a password. On a deployed server the app runs as one user, so after a maintainer unlocked it once, every student saw the developer tools (grading, diagnostics, debug reports). This only applied where `WMFM_SHOW_DEVELOPER_MODE` was set, and it contradicted the README, which says the unlock lasts for the current session only. *Fix (done):* every session starts locked and nothing is saved. Both functions were removed, `developerModeEnabled` is no longer a recognised config field (an old saved value is ignored), and a test checks that a second session starts locked.

### Medium

**M1. `.gitignore` hides 177 help pages and the stage scripts.** Confirmed. **Fixed in 1.1.6.38.**
`build*` ([.gitignore:14](../.gitignore#L14)) has no leading slash, so it matches *any* file starting with "build" anywhere in the repository. That includes 177 `man/build*.Rd` files, three of them for exported functions (`buildExplanationClaimEvidenceMap`, `buildExplanationTeachingSummary`, `buildModelPlotData`). `remotes::install_github()` therefore installs without those help pages. CI doesn't notice because `git diff` ignores ignored files. `*.sh` (line 11) means `scripts/runStage.sh`, `cleanBundles.sh` and `cleanCompleted.sh` are not under version control.
*Fix:* replace `build*` / `build/*` with `/build/`, and `*.sh` with the specific generated scripts. Then commit the man pages and scripts.

**M2. Saved API keys are world-readable on Mac/Linux.** **Fixed in 1.1.6.39** (`writeWmfmConfigFile()`).
`writeWmfmConfigCredential()` ([utils-provider-config.R:536](../R/utils-provider-config.R#L536)) writes keys to a plain JSON file with default permissions (typically 0644). *Fix:* `Sys.chmod(configPath, "0600")` after each write (lines 234, 423, 536, 560). Consider `keyring` where it is available.

**M3. The README promises credential removal, but the feature doesn't exist.** **Fixed in 1.1.6.43.** The remove button was taken out on purpose (commit 4c4bef4, 1.0.3.030), so the UI is unchanged. `removeWmfmConfigCredential()` is now exported for console use, and the README explains how to replace or remove a key.
The README says the setup dialog can "save or remove a local credential". `removeWmfmConfigCredential()` exists but nothing calls it, and there is no button. Either add the button or change the README.

**M4. The derived-variable sandbox is too restrictive for ordinary use.** Confirmed. **Fixed in 1.1.6.43.** The character whitelist in `parseSingleAssignment()` also blocked comparisons and quotes, so it was replaced by `checkDerivedVariableExpression()`, an allowlist check on the parsed expression like the formula validator's. The functions are listed once in `wmfmDerivedVariableFunctions()`; the summaries default to `na.rm = TRUE`. Also fixed: a column named like a function hid that function, and the downloaded script evaluated `data` as `utils::data` (`renderDerivedVariableScriptRhs()`).
`makeSafeEvalEnv()` ([utils-safety.R:128](../R/utils-safety.R#L128)) does not provide `(`, so `z = (x - 10) / 2` fails with *could not find function "("*. `exp`, `abs`, `mean`, `sd`, `round` and comparison operators are missing as well. Standardising a variable, the most common derived variable in teaching, is impossible. *Fix:* add `(`, `exp`, `abs`, `mean`, `sd`, `round`, `min`, `max`, `==`, `!=`, `<`, `<=`, `>`, `>=`, `&`, `|`, `!`, `ifelse`. Keep the `emptyenv()` parent. If `mean`/`sd` are added, check that `na.rm` is handled.

**M5. `runModel()` permanently changes global options.** **Fixed in 1.1.6.44.** `runModel()` restores the option on exit. `runWMFMApp()` sets it in the app's `onStart` hook and restores it with `shiny::onStop()`, because the app runs after the function returns.
`options(wmfm.ollama_base_url = ...)` ([api-runModel.R:381](../R/api-runModel.R#L381), and `app-run.R:16`) is never restored. One call with `ollamaBaseUrl` changes all later calls in the session. CRAN reviewers flag this. *Fix:* pass the URL down explicitly, or use `withr::local_options()`.

**M6. Internal stage numbers appear in user-facing text.** **Fixed in 1.1.6.44.** Messages reworded, the `reasonDetail` code `stage23.7_...` renamed, the four test files renamed and "Stage N" removed from test descriptions. The developer-scoring fixture folders (`inst/extdata/developer-scoring/stage18-9` etc.) keep their names: they are developer data, not user text.
Warnings and messages such as "Stage 49.5 profile comparisons support…", "…not currently supported in Stage 27.5." and "Question handled by the shared Stage 47 route." can reach prompts, diagnostics and the UI (`model-question-expected-comparison.R:34,173`, `model-question-prediction-glm.R:71`, `model-question-prediction-interval-policy.R:38,59`, `model-question-route.R:614`, `model-question-prediction-lm.R:91`). Four test files are also named after stages. *Fix:* reword them to describe the capability, and name the tests after the behaviour.

**M7. Deployment detection needs checking.** **Fixed in 1.1.6.45.** `CI` is no longer a signal, and `RSTUDIO_PRODUCT` counts only when it is `CONNECT` (`POSIT_PRODUCT` and `R_CONFIG_ACTIVE` added). The decision and its signal come from `wmfmDeploymentSignal()`, `runWMFMApp()` writes them to the log, and the README tells admins to set `WMFM_DEPLOYED_APP=1`.
`isWmfmDeployedApp()` treats `CI=true` as deployed, so on GitHub Actions the code takes the deployed branch while local test runs take the desktop branch. It also treats any non-empty `RSTUDIO_PRODUCT` as deployed. Check that RStudio Desktop never sets it, because if it does, desktop users lose provider setup. Since C1 is only dangerous when this function is wrong, admins should be told to set `WMFM_DEPLOYED_APP=1` explicitly. The README does not mention it.

**M8. Aliased (rank-deficient) models break the explanation audit.** Found while fixing H3, confirmed. **Fixed in 1.1.6.40** for models fitted by the app and `runModel()`: `fitWmfmModel()` rejects them with an explanation. The audit itself still fails if handed an aliased model fitted outside WMFM.
If two predictors are perfectly aliased, a coefficient is `NA` and `buildModelExplanationAudit()` stops with "`estimate` must be a single non-missing numeric value" (from `validateExplanationNumericScalar()`, reached through `buildFormattedPromptQuantityBlock()`). `runModel()` then fails. The app catches the error in `buildAppExplanationAudit()`, so the session survives, but the audit silently disappears. This is easy to hit in teaching data, for example two factors recorded with the same grouping. *Fix:* skip or flag aliased terms when building quantities, and tell the student which terms were dropped as aliased.

**M9. `glue()` silently empties a prompt when any value is `NULL`.** Found while fixing H4, confirmed. **Fixed in 1.1.6.41** (all 47 calls, guarded by `test-glue-null-safety.R`).
By default `glue()` returns `character(0)` if an interpolated value is `NULL`. In `lmToExplanationPrompt()`, a data context without a dataset name made the dataset block empty, which then emptied the whole model-summary payload: the LLM was asked to explain a model it could not see (prompt 11,951 instead of 24,223 characters). Every current caller sets the name with the context, so students were not affected. The two `glue()` calls in that function now use `.null = ""` (1.1.6.40). The other 46 `glue()` calls in `prompt-core.R`, `prompt-equation.R`, `prompt-explain.R` and `app-server-formula.R` have the same exposure. *Fix:* add `.null = ""` to each, or wrap `glue()` in a package helper that sets it.

**M10. Loading an `.rda` file after an example kept the example's context.** Found by the new server tests, confirmed. **Fixed in 1.1.6.41.**
The `.rda` branch of the upload observer did not clear `rv$loadedExample`, so the next fit attached the old example's data context, name and example tag to the uploaded data. All load paths now share `useLoadedData()`.

**M11. Computing a contrast for an untransformed `lm` response ended the session.** Found by the new server tests, confirmed. **Fixed in 1.1.6.42.**
`detectRespTransform()` returns `NULL` when the response is not transformed, and the contrast observer ([app-server-contrasts.R:713](../R/app-server-contrasts.R#L713)) then tested `NULL %in% ...` inside `if()`, which is an error. Any pairwise contrast on a model such as `Exam ~ Attend` disconnected the student. It now falls back to `"none"`.

**M12. Formula auto-building compared against a possibly missing formula box.** Found by the new server tests. **Fixed in 1.1.6.42.**
The response and bucket observers in [app-server-model-setup.R](../R/app-server-model-setup.R) compared `trimws(input$formula_text)` with `==` inside `if()`, which fails when the input has no value yet. A browser always sends `""`, so students were probably not affected. Both comparisons now use `%||% ""` and `identical()`.

### Low

**L1. Duplicate definitions.** **Fixed in 1.1.6.46.** The `scoring-llm.R` copies are removed; `test-no-duplicate-definitions.R` guards against new duplicates. `buildWmfmLlmScoringSystemPrompt()` and `buildWmfmLlmScoringUserPrompt()` are defined identically in both `prompt-score.R` and `scoring-llm.R`. Files are loaded alphabetically, so the `scoring-llm.R` copy silently wins and editing the `prompt-score.R` copy does nothing. Delete one.

**L2. Dead code.** **Fixed in 1.1.6.47** (all 13 removed). `renderModelConfidenceIntervalDetailsUi` was left over from the CI derivation panel (variance table, variance-covariance matrix, per-interval derivations), which commit 1181d58 (9 April 2026) removed from the app. *Checked 2026-12-08:* the removal was deliberate. Commit 7127d21 the same afternoon replaced the all-at-once panel with the current drill-down design ("Explain one interval" row selector, collapsed teaching note and variance-covariance matrix sections), so nothing is lost; the coefficient variances are the matrix's diagonal. Closed. These internal functions are never called anywhere: `renderModelExplanationAuditUi`, `formatBinomialOddsLabel`, `insertCiSectionBreakRows`, `renderModelConfidenceIntervalDetailsUi`, `formatExplanationAnchorInfo`, `formulaExpressionsMatch`, `formatObservationResidualRows`, `validResponseVars`, `buildAdjustmentScoringRubricGuidance`, `orderWmfmAgreementMetrics`, `classifyWmfmScoreDisagreement`, `copyTestOutput`, `storeDeveloperModePasswordHash`. (`removeWmfmConfigCredential` is now exported; see M3.)

**L3. Code only the tests use.** **Done in 1.1.6.48**, function by function:
- *Wired in:* `classifyAndRouteModelFollowupQuestion` (the app and `runModel()` repeated its two steps inline); `diagnoseQuestionAnswerAlignment` (now shown in developer diagnostics and the diagnostics JSON).
- *Deleted as superseded:* `chooseExplanationAnchor`/`buildAnchorAuditEntry` with all of `model-explanationAnchor.R` (replaced by `buildModelNumericAnchorInfo()`), `buildAppModelOutputs` (the fit observer runs the steps itself, with progress; its tests now test `buildAppEquations()`), `buildNumericAnchorUiNote`, `buildWmfmExplanationAuditSupportNotes`, `classifyExplanationClaimType`, `formatExplanationConfidenceInterval`, `listMetricComparisonMetrics`, `matchFactorLevelInFollowupText` (an alias; tests call `matchFactorLevelsInPredictionText()`), `buildNoLanguageModelAvailableMessage` (replaced by the dummy-provider messages), `buildChatProviderSetMessage` (Claude/Ollama only; provider changes now auto-save), `buildDeveloperModeUnlockedMessage`/`buildDeveloperModeLockedMessage` (the status text shows the state).
- *Also deleted:* `removeExpressionWhitespace` (orphaned by L2) and `typeLmEquations` (an unused structured-output schema).
- *Kept, then wired in (1.1.6.53):* `addAnalysisRecipePrediction` and `addAnalysisRecipeContrast`. The downloadable script has Predictions and Contrasts sections that nothing fills. Wiring them in is feature work: predictions need the resolved profile in data-column terms and back-transformation for transformed responses, and contrasts need generated R code.
 17 functions are called by tests but not by the package, so the tests check logic the app never runs. Each one is either a missed integration or code that should be deleted with its tests. The ones most likely to be missed integrations are `classifyAndRouteModelFollowupQuestion`, `diagnoseQuestionAnswerAlignment`, `chooseExplanationAnchor`, `buildAnchorAuditEntry`, `matchFactorLevelInFollowupText`, `buildNoLanguageModelAvailableMessage`, and `buildDeveloperModeUnlockedMessage` / `buildDeveloperModeLockedMessage` (the app may be using inline strings instead). The rest: `addAnalysisRecipePrediction`, `addAnalysisRecipeContrast`, `buildAppModelOutputs`, `buildChatProviderSetMessage`, `buildWmfmExplanationAuditSupportNotes`, `classifyExplanationClaimType`, `formatExplanationConfidenceInterval`, `buildNumericAnchorUiNote`, `listMetricComparisonMetrics`.

**L4. Values computed and never used** **Fixed in 1.1.6.49.** None of the first three was a lost feature: `equationFallbackUsed` was a stray local (the returned field is used), `appServer()` stored two reactives that the explanation observers already use internally, and `generation` is used by the diagnostics JSON, just not the panel. The others are removed. `lmToPrompt()`'s `coefText`, `extraRules` and `predInfo` were false positives (they are used in the `glue()` template). After the fix, a `codetools` scan that ignores variables used in `glue()` templates finds no unused locals. Note that `usesDescriptiveOnlyLanguage` and `uncertaintyTypeClaim` are still recorded on each run and shown by `describeField()`; they just don't feed any deterministic score. (from `codetools`; the many false positives from variables used inside `glue()` strings are left out): `equationFallbackUsed` (`app-equation-runtime.R:8`), `modelExplanationTeachingSummary` and `modelExplanationClaimEvidenceMap` (`app-server.R:81-82`), `generation` (`app-explanation-diagnostics-ui.R:17`), `requestsConfidenceInterval` (`model-question-prediction-glm.R:38`; harmless, because the GLM CI is always computed), `predictorNorm` (`model-question-prediction-lm.R:705`), `detMin`/`llmMax` (`scoring-comparison.R:155,158`), `usesDescriptiveOnlyLanguage`/`uncertaintyTypeClaim` (`scoring-runRecords-core.R:272,354`), and `lmToPrompt()`'s `coefText`, `extraRules`, `predInfo` (`prompt-equation.R`). The first three are the ones to check: each could be a feature that was computed but never wired into the output.

**L5. Column names reach raw HTML.** **Fixed in 1.1.6.50.** The formula TeX is built by `buildModelFormulaTex()` and passed to `withMathJax()` as plain text, which Shiny escapes. Names and levels are wrapped in `\text{}` (`formatModelFormulaTexText()`), which also fixes a commoner bug: any column name with an underscore broke MathJax (double subscript). Non-syntactic factor names (backticked in `term.labels`) are now recognised as factors. The MathJax formula display ([app-server-formula.R:189](../R/app-server-formula.R#L189)) wraps column names in `HTML()` without escaping. A crafted column name in an uploaded file could inject markup. Usually this is self-XSS (the user's own file), but it is worth escaping.

**L7. The residual plot's loess smoother warns for factor-only models.** **Fixed in 1.1.6.51.** No smoother below 10 distinct fitted values (`hasEnoughFittedValuesForSmoother()`), in both plots and in the script (`renderAnalysisRecipeSmootherLines()`); the app now names `loess` like the script, which also silences ggplot2's method message. A factor-only model has only as many distinct fitted values as cells, so `geom_smooth()` gives `pseudoinverse used` and similar warnings (console only). Consider `method = "lm"` or no smoother when there are fewer than about 10 distinct fitted values.

**L6. Repository hygiene.** *Checked 2026-12-07:* git counts only about 17 MB of objects. The 188 MB on disk is about 4,000 loose (unpacked) objects plus 341 Dropbox "conflicted copy" files inside `.git` (38 MB, copies of `index` and of reflogs, which git ignores). Both come from keeping the repository in Dropbox. **Done 2026-12-07:** conflict copies and the stage zip deleted, `git gc` run; `.git` is now 7.4 MB. The tracked `dev/` and `reports/` folders are small (about 8 MB) and were left in place. Do not run `git worktree prune` on Windows: the `wmfm-pr-docs` worktree lives on the Mac. 255 tracked files under `reports/` and `dev/` (generated CSVs and context notes); the `.git` folder is 186 MB. A stage zip is in the repository root (ignored, but worth deleting). Consider moving generated reports out of the repository or into a release asset.

## Suggested order of work

1. **C1** (formula validation). It is the only finding that matters for a deployed app, and it is small.
2. **H2** (a one-line fix with a test), then **H1**.
3. **M1** (`.gitignore`, then commit the man pages and scripts) and **M2** (`chmod`). Both are quick.
4. **H3** (one shared fitting function). This also removes the H2 divergence for good.
5. **H4** (hash the prompt for the cache key).
6. **H5**: start a `testServer()` suite, using C1/H1/H2 as the first regression tests, and remove source-text tests as each flow gets covered.
7. The rest (M3–M7, L1–L6) as clean-up stages.
