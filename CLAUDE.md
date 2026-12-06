# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

WMFM ("What's My Fitted Model?") is an R package wrapping a Shiny teaching app: students build `lm`/logistic/Poisson models by drag-and-drop, and the app shows deterministic fitted equations plus an LLM-written plain-language explanation. The package also has a command-line API for generating, scoring and grading explanations in bulk. The general R workflow (document/test/check/build, build-number bumps, `commitTools`) is in the parent `../CLAUDE.md` and the `r-development-style` skill. Only WMFM-specific points are listed here.

Read `dev/STATUS.md` and `dev/LOG.md` before starting work, and update them before finishing (see `../CLAUDE.md`). The latest full code review, with prioritised open issues, is in `dev/code-review-2026-12-07.md`.

## Commands

```sh
Rscript -e 'devtools::test(filter = "app-server-formula-observers")'   # one file
Rscript -e 'WMFM::runWMFMApp()'                                          # launch the app
```

CI (`.github/workflows/r-tests.yaml`) is stricter than a plain local check, so match it before pushing:
1. It runs `devtools::document()` and fails if `NAMESPACE` or `man/` change. Always commit regenerated docs.
2. It runs `devtools::test()`.
3. It runs `devtools::check(error_on = "note")`, so **a NOTE fails the build**.

`scripts/checkRStringEscapes.R` and `scripts/checkCranReviewerIssues.R` are helper linters. String-escape errors in R source have broken stages before.

## Architecture

All code is flat in `R/`. The filename prefix tells you the layer:

- `app-*`: the Shiny app. `app-run.R` (`runWMFMApp()`) → `app-ui.R` + `app-server.R`. `appServer()` is only a coordinator: it builds shared state (`createAppServerReactiveState()` → `rv`, `modelFit`) and calls `register*Observers()` functions, each in its own `app-server-<area>.R`. Pure logic goes in a matching `*-helpers.R` file so it can be tested without a session. The tests are named the same way (`test-app-server-<area>-helpers.R` / `-observers.R`).
- `model-*`: deterministic statistics with no LLM: equations (`model-equation-*`), CIs, contrasts, factor handling, response back-transformation, and the explanation audit/claim-evidence/validation machinery. `model-question-*` is the **question routing** system (Stage 49): it classifies a user's research or follow-up question (`model-question-classifier.R`, `model-question-route.R`), computes the answer deterministically (prediction, unit change, comparison, residual, and so on), and passes it to the explanation prompt.
- `prompt-*`: builds LLM prompts. The LLM is told what to say, using deterministic quantities computed in `model-*`. It should not compute numbers itself.
- `utils-llm.R` / `utils-provider-config.R`: `getChatProvider()` picks an `ellmer` backend (Ollama, Claude, OpenAI) from options (`wmfm.chat_backend`, etc.), env vars and the user config file (`getWmfmConfigPath()`). A "dummy" provider stands in when nothing is configured. Explanation results are cached in an internal environment.
- `api-*`: exported command-line entry points. `runModel()` returns a `wmfmModel` and accepts `generateExplanation = FALSE` for offline/deterministic use. Then come `score()`, `grade()`, `compare()`, `stability()`, `diagnose()`, `describeField()` and `generateBadExplanation()`.
- `class-*` / `methods-*`: S3 classes (`wmfmModel`, `wmfmRuns`, `wmfmScores`, `wmfmGrade`, `wmfmGradeListObj`, `analysisRecipe`) and their `print`/`summary`/`plot`/`score`/`compare` methods. The file is named `methods-<generic>-<class>.R`.
- `scoring-*`: the evaluation framework for explanation quality. It has a metric registry (`scoring-metricRegistry.R`), deterministic and LLM-based scoring, repeated-run stability, and agreement between scorers.
- `analysis-recipe-*`: builds a downloadable, reproducible analysis script from the app state.

`inst/extdata/examples/` holds the built-in example datasets/scenarios (`listWMFMExamples()`), and `inst/extdata/developer-scoring/` holds scoring fixtures.

### Configuration and modes

- Environment variables: `ANTHROPIC_API_KEY` / `OPENAI_API_KEY`; `WMFM_DEPLOYED_APP` and `WMFM_ALLOW_*` (whether browser users may enter credentials or providers, which they must not in deployed apps); `WMFM_SHOW_DEVELOPER_MODE` + `WMFM_DEVELOPER_MODE_PASSWORD_HASH` (from `makeDeveloperModePasswordHash()`). Environment variables override locally saved credentials. API key values must never appear in UI text, logs, tests or docs.
- Developer mode only exposes diagnostics, grading and debug reports, never extra statistics for students. It is unlocked per session, and the observers receive a `developerModeUnlocked` reactive.

## Tests

- Tests must not call a real LLM. Use `runModel(..., generateExplanation = FALSE)`, the fixtures in `tests/testthat/helper-*.R` (fake `wmfmRuns`/`wmfmScores`, offline models, STATS20x data), or `local_mocked_bindings()`.
- Some tests read package **source text** through `readPackageText()` / `findWmfmProjectFile()` to assert on code structure. They skip when the source tree is not available, for example in an installed-package check. If you rename or move code, these tests may need updating too. They are a legacy pattern: they can't detect broken behaviour. New app tests should drive the server with `shiny::testServer()` instead.

## Staged development

Work is organised into numbered stages (for example "Stage 49.8"). Branch names, commit messages and `NEWS.md` all use these numbers. Some stages are drafted in ChatGPT: `scripts/makeChatgptBundle.R --stage X` packages context, and `bash scripts/runStage.sh X` applies a returned `~/Downloads/wmfm_stageX_bundle.zip` (runner plus changes zip) to this repository. `dev/Completed/` holds the context/design notes from finished stages, which are useful background on why things are built the way they are. `chatgpt-bundles/`, `reports/`, `dev/`, `scripts/` and stage zips are excluded from the build by `.Rbuildignore`. Don't add package code there.
