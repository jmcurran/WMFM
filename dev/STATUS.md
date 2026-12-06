# WMFM status

Last updated: 2026-12-07. Version 1.1.6.41 on `master`.

## Where things stand

- Stage 49 (question-aware explanations and question routing) is complete and merged.
- The full test suite passes (4,914 expectations; 3 file-permission tests skip on Windows and run on CI) and `R CMD check` is clean.
- A complete code review was done on 2026-12-07: see [code-review-2026-12-07.md](code-review-2026-12-07.md).

## Done from the review

- 1.1.6.38: C1 (formula code injection), H1 (fit errors/warnings), H2 (ordered-factor baseline), M1 (`.gitignore`).
- 1.1.6.39: M2 (private config file), H3 (one shared fitting function, `fitWmfmModel()`).
- 1.1.6.40: H4 (LLM cache keyed on prompt + provider), M8 (aliased models rejected with an explanation).
- 1.1.6.41: M9 (`glue()` NULL safety everywhere), M10 (`.rda` load kept an example's context), most of H5 (end-to-end server tests).

## Next work, in priority order (from the review)

1. **Finish H5:** add server flows for contrasts, fitted equations, the student-explanation workflow and developer mode, using `helper-app-server.R` (`localWmfmAppTestEnv()`, `withAppTestServer()`, `appTestUpload()`, `appTestFit()`). Retire the 19 remaining source-text test files as each flow gets covered.
2. Medium and low items in the review (M3–M7, L1–L7).

## Notes for working on this project

- The workspace-level and project `CLAUDE.md` files describe the commands and architecture.
- CI fails on any `R CMD check` NOTE, and on `NAMESPACE`/`man/` being out of date after `devtools::document()`.
- To test app behaviour, drive the real server: see `tests/testthat/test-app-server-flows.R`. Always use `withAppTestServer()` rather than `shiny::testServer()` directly, because the latter leaves `shiny` attached, which masks `WMFM::runExample()` in later test files.
