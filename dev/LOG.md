# WMFM development log

Newest entries first. Earlier history is in `NEWS.md`, the git log and the stage notes in `dev/Completed/`.

## 2026-12-07

- Added `CLAUDE.md` (commands, architecture, testing rules, staged workflow) and listed it in `.Rbuildignore`. Without that, CI's `error_on = "note"` check would fail on it.
- Fixed the README developer-mode instructions: `wmfm::` → `WMFM::`, and removed a stray closing quote in the `.Renviron` example.
- Replaced the README test assertion that developer mode is *not* documented, which had failed since the developer-mode section was added. The new test checks that the developer-mode instructions use runnable code.
- Started `STATUS.md` and this log, because the work spans machines and sessions.
- Full code review. Ran the tests, `R CMD check`, dead/duplicate-code analysis, `codetools` usage checks and a nested-observer scan, and read the security-sensitive and model-fitting code closely. Findings and priorities are in `dev/code-review-2026-12-07.md`. The most serious is formula code injection in deployed apps (C1).
