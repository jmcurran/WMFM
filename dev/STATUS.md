# WMFM status

Last updated: 2026-12-09. Version 1.1.6.77 on `master`. Preparing the CRAN release 1.2.0 (Stage 50).

## Where things stand

- Stage 49 (question-aware explanations and question routing) is complete and merged.
- The full test suite passes (5,052 expectations; 3 file-permission tests skip on Windows and run on CI) and `R CMD check --as-cran` is clean on R 4.6.1 and R 4.5.3 (Windows).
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
- 1.1.6.55: editing either question after a fit re-routes it and clears the stale explanation.

## Stage 50: CRAN release 1.2.0

The last CRAN release is 1.1.4 (published 2026-07-23), from commit 0af9825, now tagged `v1.1.4`. The release brief, decisions and stocktake are in `LOG.md` (2026-12-08).

Done:
- 50.1 (1.1.6.56-57): tests that drive the whole server skip on CRAN (one smoke test stays); CRAN-style test time 128 s -> 58 s, full `--as-cran` check 4 min 42 s -> 3 min 24 s (1.1.4: 2 min 57 s). GitHub Actions runs the test suite on Ubuntu, Windows and macOS; docs check and R CMD check on Ubuntu only.
- 50.2 (1.1.6.58): user-facing 1.2.0 NEWS entry (development entries kept below it), README "Getting started", updated Description.
- 50.3 (1.1.6.59-63): fixes found while preparing the acceptance checklist: average-response questions, the pass/success threshold request, the GLM computation note in student answers, 16 bundled examples' general research questions that asked for predictor values (a Stage 49 regression), and "related to" wording. Acceptance checklist: [release-1.2.0-acceptance-checklist.md](release-1.2.0-acceptance-checklist.md).
- Platform checks of development builds: local `--as-cran` OK on R 4.6.1 and 4.5.3 (1.1.6.58); mac-builder (R 4.6.1, macOS arm64), win-builder R-devel and R-release 4.6.2 all Status OK for 1.1.6.63. Logs in `release-1.2.0-checks/`; summary in [release-1.2.0-readiness.md](release-1.2.0-readiness.md).
- 50.4 (1.1.6.64): `makeWmfmDeterministicCategoryColors()` returned `NA` colours with `bitwXor()` warnings (also in 1.1.4); found in the win-builder example output.
- Draft `cran-comments.md` (build-ignored); reverse dependencies: none.
- GitHub Actions for 1.1.6.64 (d2ecdd5): passed on Ubuntu (with R CMD check), Windows and macOS.
- Acceptance part 1 with Claude (on 1.1.6.64) reviewed; fixes in 50.5 (1.1.6.65-75), one build each: 0/1 logistic success level; follow-up filter removing ordinary sentences; causal and other unsupported research questions; estimate-only answer check (now estimate, both bounds and interval type); semicolon clean-up; Poisson factor ratios; over-dispersion note; interval-overlap reasoning; comparison and interval wording; normal quantile for glm intervals; language-model failures reported in the app (1.1.6.75). Details in `LOG.md`. Report number highlighting fixed in the harness. The Ollama runs (A2, A5, A9) all failed at the provider call because the Ollama instance was offline (James, 2026-12-08), so they had to be run again. On 2026-12-09 the server answered but could not load the plain `gpt-oss` tag (an old model; HTTP 500); James reran A2, A5 and A9 with `gpt-oss:120b` (15-25 s each) and `gemma4:31b-mlx` (86-103 s): all numbers correct in both. Two fixes followed: 1.1.6.76 (a stray capital "For" from the clean-up rules, seen in the gemma A5 run) and 1.1.6.77 (default Ollama model `gpt-oss:120b`).

Next:
1. James reruns the affected acceptance scenarios from the source tree (one run each):
   - Claude: `runAcceptance(provider = "claude", scenarios = c("A1", "A6", "A7", "A8", "A9", "A10", "AF1", "B1", "B2", "B3", "C1", "C2", "C3"), rerun = TRUE, useSourceTree = TRUE)`. A2-A5 and A7b are affected only by the interval-format wording and are not rerun.
   - Ollama: done on 2026-12-09 with `gpt-oss:120b` and `gemma4:31b-mlx` (results in `dev/acceptance/runs/`); James to record verdicts in their `assessment.csv`.
   - Then part 2 in the browser with `launchPrefilledApp()`, and the `name = value` decision for WMFM's appended answers.
2. Release candidate: version 1.2.0, `devtools::document()`, build, then the final-tarball checks listed in [release-1.2.0-readiness.md](release-1.2.0-readiness.md); complete `cran-comments.md` from them. Confirm reverse dependencies again.
3. Submission target 18 December 2026 (CRAN usually closes late December to early January); January if anything substantive comes up. After acceptance: tag `v1.2.0`, GitHub release, development continues at 1.2.0.1.

Later (not for 1.2.0):
- Move the configuration file from `~/.wmfm` to `tools::R_user_dir("WMFM", "config")`, with migration of existing files.
- `getAdjustedPrimaryEffectSummary()` reports a raw coefficient with a t interval; for a glm with adjustment roles that would be on the link scale.
- Follow-up questions are recognised as predictions only with "predict"/"predicted"; research questions accept more wording. Consider sharing the research-question parser.

## Notes for working on this project

- The repository lives in Dropbox, which creates "conflicted copy" files inside `.git` when two computers touch it. The copies themselves can be deleted, but Dropbox can also replace `.git/index` while git is working: on 2026-12-08 a commit made after an `index.lock` error contained only the staged files. After a lock error, check `git status` and that `git ls-tree -r HEAD | wc -l` is about 1,500 after committing. Run `git gc` only when the repository is not open elsewhere. Never run `git worktree prune` on Windows: the `wmfm-pr-docs` worktree is on the Mac.

- Bump the build number (fourth version component) for every individual repair, not once per batch of fixes (James, 2026-12-07).

- The workspace-level and project `CLAUDE.md` files describe the commands and architecture.
- Run the tests with `WMFM_SHOW_DEVELOPER_MODE` unset before pushing: it is set on James's Windows machine but not on CI, so a test that renders developer-only UI can pass locally and fail on CI.
- CI fails on any `R CMD check` NOTE, and on `NAMESPACE`/`man/` being out of date after `devtools::document()`.
- To test app behaviour, drive the real server: see `tests/testthat/test-app-server-flows*.R`. Always use `withAppTestServer()` rather than `shiny::testServer()` directly. It flushes the server once before the test body (otherwise `ignoreInit = TRUE` observers ignore the first value a test sets), and it detaches `shiny` afterwards (otherwise `shiny::runExample()` masks `WMFM::runExample()` in later test files). `localWmfmAppTestEnv()` records notifications and dialogs; `appTestModal()` finds a dialog by its content. To test the UI, check `renderedAppUi()` rather than `app-ui.R`.
