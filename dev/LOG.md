# WMFM development log

Newest entries first. Earlier history is in `NEWS.md`, the git log and the stage notes in `dev/Completed/`.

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
