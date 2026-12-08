# WMFM 1.2.0: release readiness

Last updated 2026-12-08. The current CRAN release is 1.1.4 (2026-07-23), tagged `v1.1.4`. Nothing has been submitted to CRAN.

This report keeps two kinds of evidence apart:

- **Development-build validation**: checks of development builds (1.1.6.55–1.1.6.63). These show the package is in good shape on each platform, but they are not checks of the tarball that will be submitted.
- **Final tarball validation**: checks of the exact `WMFM_1.2.0.tar.gz` that will be submitted. None of these has been done yet. They start only after the manual acceptance testing has passed.

The logs are kept in [release-1.2.0-checks/](release-1.2.0-checks/), one folder per check, because the win-builder and mac-builder results are deleted after about 72 hours.

## Status at a glance

| Item | State |
|---|---|
| Blocking issues | None known |
| Manual acceptance testing ([checklist](release-1.2.0-acceptance-checklist.md)) | Waiting for James |
| GitHub Actions on Ubuntu, Windows and macOS | Passed for 1.1.6.64 (run 47964921986) |
| Final 1.2.0 tarball checks | Not started (after acceptance testing) |
| `cran-comments.md` | Draft; the final tarball's results still to be filled in |
| Reverse dependencies | None on CRAN (checked 2026-12-08; check again before submitting) |
| Submission target | 18 December 2026; January if anything substantive comes up |

## Development-build validation

### R CMD check

| Build | Where | R version | Platform | Result | Times | Log |
|---|---|---|---|---|---|---|
| 1.1.6.58 | Local, `--as-cran` | 4.6.1 | Windows 11, x86_64 | Status: OK | Full check 3 min 24 s; tests 58 s | [log](release-1.2.0-checks/1.1.6.58-local-windows-r461/) |
| 1.1.6.58 | Local, `--as-cran` | 4.5.3 (oldrel) | Windows 11, x86_64 | Status: OK | — | [log](release-1.2.0-checks/1.1.6.58-local-windows-r453/) |
| 1.1.6.63 | Mac-builder | 4.6.1 Patched (r90311) | macOS, aarch64-apple-darwin23 | Status: OK | Tests 38 s elapsed; examples 1 s | [log](release-1.2.0-checks/1.1.6.63-mac-builder-release/) |
| 1.1.6.63 | Win-builder | R-release 4.6.2 | Windows Server 2022, x86_64 | Status: OK | Install 48 s; check 503 s; tests 149 s | [log](release-1.2.0-checks/1.1.6.63-win-builder-release/) |
| 1.1.6.63 | Win-builder | R-devel (2026-11-17 r90926) | Windows Server 2022, x86_64 | Status: OK | Install 50 s; check 456 s; tests 164 s | [log](release-1.2.0-checks/1.1.6.63-win-builder-devel/) |

On both win-builder checks, "CRAN incoming feasibility" was OK with no notes. The tests gave `[ FAIL 0 | WARN 0 | SKIP 82 | PASS 4634 ]`. The 82 skipped tests are the ones that drive the whole Shiny server (skipped on CRAN by design, and run locally and on GitHub Actions), plus the tests that read the package source tree, which is not installed. James considers the Windows check time resolved; no further test-suite optimisation is planned.

### GitHub Actions

Run 47964921986 for 1.1.6.64 (commit d2ecdd5), 2026-12-08, the first run on three platforms: all three jobs succeeded. Ubuntu ran the documentation check, `devtools::test()` and `devtools::check(error_on = "note")` (8 min 45 s in all). Windows (6 min) and macOS (4 min 21 s) ran `devtools::test()`.

### What the logs showed

The win-builder example output (`WMFM-Ex.Rout`, on both R versions) had six `bitwXor()` warnings from the example for `makeWmfmDeterministicCategoryColors()`. The function returned `NA` instead of a colour for every category except the missing-value label. R CMD check does not treat warnings in example output as a problem, so the status stayed OK. The bug was already in 1.1.4. It was fixed in 1.1.6.64 (Stage 50.4), with a new test. No other warnings or errors appear in the logs.

### Local test suite

At 1.1.6.64, with `WMFM_SHOW_DEVELOPER_MODE` unset: 5,057 passed, 0 failed, 3 skipped (the file-permission tests, which do not apply on Windows).

### Not yet checked

- R-devel locally. (Win-builder covers R-devel on Windows.)
- Linux under `--as-cran` on R-devel. GitHub Actions checks Ubuntu with `devtools::check()` on R-release.
- 1.1.6.64 on win-builder or mac-builder. It changes one function and its test; the final tarball checks will cover it.

## Final tarball validation (to do after acceptance testing)

1. Set the version to 1.2.0 and change the top NEWS entry to say it is the release; run `devtools::document()`.
2. Build `WMFM_1.2.0.tar.gz` once, and record its size and SHA-256 checksum here.
3. Check that exact tarball:
   - `R CMD check --as-cran` locally, on R-release and R-oldrel;
   - win-builder, R-devel and R-release;
   - mac-builder;
   - GitHub Actions on the release commit.
4. Install from the tarball and start the app once.
5. Check reverse dependencies again.
6. Fill in `cran-comments.md` from these results.
7. Ask James for approval before anything is submitted.

| Check of `WMFM_1.2.0.tar.gz` | Result |
|---|---|
| SHA-256 | — |
| Local `--as-cran`, R-release | — |
| Local `--as-cran`, R-oldrel | — |
| Win-builder R-devel | — |
| Win-builder R-release | — |
| Mac-builder | — |
| GitHub Actions (Ubuntu R CMD check; tests on three platforms) | — |

## Known limitations shipped in 1.2.0

These are recorded, not fixed, and none is new since 1.1.4. They are listed in the acceptance checklist.

- Follow-up questions are recognised as predictions only when they say "predict" or "predicted".
- Predictors must be referred to by their names in the data (for example `wt`, not "weighing").
- "What are the odds of …?" does not get a computed answer.
- A comparison of two groups needs "versus", "compared with" or "compare with" between them.
- The configuration file is still in `~/.wmfm`, as in 1.1.4. It is written only when the user saves settings. Moving it to `tools::R_user_dir()` is planned for a later release.
