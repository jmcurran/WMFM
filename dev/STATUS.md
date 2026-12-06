# WMFM status

Last updated: 2026-12-07. Version 1.1.6.37 on `master`.

## Where things stand

- Stage 49 (question-aware explanations and question routing) is complete and merged.
- The full test suite passes (4,788 expectations) and `R CMD check` is clean.
- A complete code review was done on 2026-12-07: see [code-review-2026-12-07.md](code-review-2026-12-07.md).

## Next work, in priority order (from the review)

1. **C1:** validate the free-text model formula without evaluating it. Any user of a deployed app can currently run R code on the server.
2. **H2:** `coerceWmfmFactor()` re-sorts ordered-factor levels alphabetically, which gives the wrong baseline.
3. **H1:** catch `lm()`/`glm()` errors in the fit observer, which currently end the session, and show fit warnings (separation, convergence) to the student.
4. **M1:** `.gitignore` `build*` hides 177 `man/` pages, and `*.sh` hides the stage scripts.
5. **M2:** set `0600` permissions on the saved-credential config file.
6. **H3:** one shared model-fitting function for the app and `runModel()`.
7. **H4:** key the explanation cache on a hash of the prompt plus the provider.
8. **H5:** add `shiny::testServer()` tests and retire the source-text tests.
9. Medium and low items in the review.

## Notes for working on this project

- The workspace-level and project `CLAUDE.md` files describe the commands and architecture.
- CI fails on any `R CMD check` NOTE, and on `NAMESPACE`/`man/` being out of date after `devtools::document()`.
