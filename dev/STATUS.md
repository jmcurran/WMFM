# WMFM status

Last updated: 2026-12-07. Version 1.1.6.40 on `master`.

## Where things stand

- Stage 49 (question-aware explanations and question routing) is complete and merged.
- The full test suite passes (4,907 expectations; 3 file-permission tests skip on Windows and run on CI) and `R CMD check` is clean.
- A complete code review was done on 2026-12-07: see [code-review-2026-12-07.md](code-review-2026-12-07.md).

## Done from the review

- 1.1.6.38: C1 (formula code injection), H1 (fit errors/warnings), H2 (ordered-factor baseline), M1 (`.gitignore`).
- 1.1.6.39: M2 (private config file), H3 (one shared fitting function, `fitWmfmModel()`).
- 1.1.6.40: H4 (LLM cache keyed on prompt + provider), M8 (aliased models rejected with an explanation), and part of M9 (the `glue()` NULL trap in the explanation prompt).

## Next work, in priority order (from the review)

1. **H5:** add `shiny::testServer()` tests and retire the source-text tests. A working pattern for driving the fit observer (mock `showNotification` in the package imports environment, and set `researchQuestion`) is described in the 2026-12-07 log entries.
2. **M9:** add `.null = ""` to the remaining 46 `glue()` calls.
3. Medium and low items in the review (M3–M7, L1–L6).

## Notes for working on this project

- The workspace-level and project `CLAUDE.md` files describe the commands and architecture.
- CI fails on any `R CMD check` NOTE, and on `NAMESPACE`/`man/` being out of date after `devtools::document()`.
