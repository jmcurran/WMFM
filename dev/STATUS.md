# WMFM status

Last updated: 2026-12-07. Version 1.1.6.54 on `master`.

## Where things stand

- Stage 49 (question-aware explanations and question routing) is complete and merged.
- The full test suite passes (4,923 expectations; 3 file-permission tests skip on Windows and run on CI) and `R CMD check` is clean.
- A complete code review was done on 2026-12-07: see [code-review-2026-12-07.md](code-review-2026-12-07.md).

## Done from the review

- 1.1.6.38: C1 (formula code injection), H1 (fit errors/warnings), H2 (ordered-factor baseline), M1 (`.gitignore`).
- 1.1.6.39: M2 (private config file), H3 (one shared fitting function, `fitWmfmModel()`).
- 1.1.6.40: H4 (LLM cache keyed on prompt + provider), M8 (aliased models rejected with an explanation).
- 1.1.6.41: M9 (`glue()` NULL safety everywhere), M10 (`.rda` load kept an example's context), most of H5 (end-to-end server tests).
- 1.1.6.42: H5 finished; H6 (developer mode stayed unlocked for later sessions), M11 (contrast crash) and M12 (formula comparison), all found by the new tests.
- 1.1.6.43: M3 (credential removal: README fixed, `removeWmfmConfigCredential()` exported), M4 (derived-variable expressions checked by an allowlist; many more functions; script matches the app).
- 1.1.6.44: M5 (Ollama URL option scoped to the call or the app run), M6 (stage numbers removed from messages and test names).
- 1.1.6.45: M7 (deployment detection tightened, logged at start-up, documented).
- 1.1.6.46: L1 (duplicate scoring prompt builders removed).
- 1.1.6.47: L2 (13 unused functions removed).
- 1.1.6.48: L3 (test-only code wired in or removed; alignment check shown in developer diagnostics).
- 1.1.6.49: L4 (unused values removed; two "This stage" messages reworded).
- 1.1.6.50: L5 (model formula escaped; underscores in names no longer break MathJax). L6 (`.git` cleaned; no code change).
- 1.1.6.51: L7 (no trend smoother with fewer than 10 distinct fitted values).
- 1.1.6.52: fixed the provider-settings test that depended on `WMFM_SHOW_DEVELOPER_MODE`; GitHub Actions had failed on it since 1.1.6.41.
- 1.1.6.53: the downloaded script now includes the predictions and contrasts the app computed (the L3 decision: James chose to add them).
- 1.1.6.54: research questions about one individual get the full explanation plus the prediction; values written in words, fractions, percentages and ranges are understood (not a review item: James found it on the Mac).

## Next work, in priority order (from the review)

1. Every item in the 2026-12-07 review is now done.
2. Decide whether to restore the CI derivation panel (L2; removed in commit 1181d58).
3. Editing the research question after a fit does not re-route it: the explanation and routing still use the question from the last fit until "Fit model" is pressed again, while the Model Explanation tab shows the new text. See LOG 2026-12-07 (sixteenth session).

## Notes for working on this project

- The repository lives in Dropbox, which creates "conflicted copy" files inside `.git` when two computers touch it. They are harmless and can be deleted. Run `git gc` only when the repository is not open elsewhere. Never run `git worktree prune` on Windows: the `wmfm-pr-docs` worktree is on the Mac.

- Bump the build number (fourth version component) for every individual repair, not once per batch of fixes (James, 2026-12-07).

- The workspace-level and project `CLAUDE.md` files describe the commands and architecture.
- Run the tests with `WMFM_SHOW_DEVELOPER_MODE` unset before pushing: it is set on James's Windows machine but not on CI, so a test that renders developer-only UI can pass locally and fail on CI.
- CI fails on any `R CMD check` NOTE, and on `NAMESPACE`/`man/` being out of date after `devtools::document()`.
- To test app behaviour, drive the real server: see `tests/testthat/test-app-server-flows*.R`. Always use `withAppTestServer()` rather than `shiny::testServer()` directly. It flushes the server once before the test body (otherwise `ignoreInit = TRUE` observers ignore the first value a test sets), and it detaches `shiny` afterwards (otherwise `shiny::runExample()` masks `WMFM::runExample()` in later test files). `localWmfmAppTestEnv()` records notifications and dialogs; `appTestModal()` finds a dialog by its content. To test the UI, check `renderedAppUi()` rather than `app-ui.R`.
