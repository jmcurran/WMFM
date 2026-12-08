# WMFM 1.2.0: acceptance testing with real language models

Build under test: 1.1.6.64 or later. Check with `packageVersion("WMFM")`.

Automated tests never call a real language model. This acceptance testing covers what only a real model can show: that the generated explanations are statistically correct and good teaching, and that WMFM's own numbers reach the student unchanged.

The testing comes in two parts:

1. **Generated explanations (scripted).** 18 scenarios run through a harness, which writes a report for you to read. You don't enter any questions or set up any models.
2. **Things only the app in a browser can show (manual).** Editing questions after a fit, downloading the script, and how the explanation looks on screen. The launcher opens the app with the example already loaded, the question typed and the model fitted.

Everything for both parts is in `dev/acceptance/`, which is excluded from the package build.

## What every generated explanation must do

These criteria apply to every explanation, in both parts. The report repeats them.

1. It explains the model first (what is modelled, the effects with their confidence intervals, how well the model fits) and answers the research question in its final paragraph.
2. Every number matches the expected values to the rounding shown. The language model must not invent or recompute numbers.
3. Confidence intervals are described as uncertainty about a mean or an effect. Prediction intervals are described as the range for one individual. The two are never confused.
4. It makes no causal claims from observational data.
5. Any value WMFM assumed (from a fraction, percentage, range or a word such as "good") is stated once, in plain words.
6. It contains no `name = value` notation, no R code and no internal labels (route names, "Stage", `stats::predict`).

## Part 1: generated explanations (scripted)

### How the harness works

`dev/acceptance/acceptance-harness.R` runs each scenario through the app's own server code, using `shiny::testServer()` without a browser. For each scenario it does what you would do in the app: load the example, set the model type and formula, type the research question and the follow-up question, press **Fit model**, then **Generate explanation**. The explanation it records is therefore exactly the one the app would show, with the same example context, prompt and post-processing.

For each scenario the report shows:
- the questions;
- what to look for;
- WMFM's computed answer next to the expected value from base R (`lm()`, `glm()`, `predict()` on the original data), marked **agree** or **differ**;
- reference values for the model (the effects, R-squared, odds ratio and so on);
- the generated explanation;
- under the explanation, the numbers it contains, each marked as matching an expected value or not;
- flags for text that may break criterion 6.

A collapsed section has WMFM's appended deterministic text, the routing, and the full prompt sent to the language model.

### Running it

From the package root, in a fresh R session, with the build under test installed:

```r
source("dev/acceptance/acceptance-harness.R")

# Optional, and needs no language model: check that every scenario fits and
# that WMFM's numbers agree with base R. (On 8 December 2026 all 14 scenarios
# with a computed answer agreed.)
runAcceptance(dryRun = TRUE)

# All 18 scenarios with Claude: ANTHROPIC_API_KEY set, or a credential saved
# through the app's provider setup. model = NULL uses WMFM's default Claude model.
runAcceptance(provider = "claude")

# Repeat A2, A5 and A9 with Ollama, if it is set up.
runAcceptance(provider = "ollama", model = "gpt-oss", scenarios = c("A2", "A5", "A9"))
```

- **Where results go:** each run writes to its own folder, `dev/acceptance/runs/<provider>-<model>/`. The folder holds `report.html`, `assessment.csv` and one result file per scenario.
- **Interrupted runs:** each result is saved as soon as its scenario finishes. If a run stops, call the same command again: it skips the scenarios that are finished and runs the rest.
- **One scenario again:** `runAcceptance(provider = "claude", scenarios = "A4", rerun = TRUE)`, for example after a fix. The report is rebuilt at the end of every run.
- **Recording your assessment:** fill in `assessment.csv` in the run folder, with **Pass**, **Fail** or **Note** and a comment for each scenario. Then run `writeAcceptanceReport("dev/acceptance/runs/claude-default")` to show your assessment in the report's summary.
- **Before sending your notes:** for a failure, the explanation text is already in the report, so the scenario id is enough. Any failure becomes its own fix, with its own build number.
- **Cost:** a full Claude run makes 18 explanation calls, one per scenario. The cache is emptied before each scenario, so every scenario asks the model afresh.
- **Which WMFM is tested:** `useSourceTree = TRUE` tests the source tree instead of the installed package. The report header says which was tested.

### The scenarios

Questions are given exactly as the harness types them. "Example's own" means the question the example loads with is left in place.

| Id | Example and model | Research question | Follow-up question |
|---|---|---|---|
| A1 | Course, `Exam ~ Attend + Test` | Example's own | Example's own (Test = 10) |
| A2 | Course | If I attend class regularly and get 15/20 in the test, what will I get in the final exam? | None |
| A3 | Course | If I attend class regularly and get 75% in the test, what will I get in the exam? | None |
| A4 | Course | If I attend class and got 15-18 in the test, what will my exam mark be? | None |
| A5 | Course | If I attend class regularly and I get a good mark in the test, then will I get a good mark in the final exam? | None |
| A6 | Course | If I attend class, will I do well in the exam? | None |
| A7 | Course | Will I pass the exam if I attend class and get 15 in the test? | None |
| A7b | Course | A7's question, then "Pass means Exam is at least 55." | None |
| A8 | Course | What is the average exam mark for students who attend class and get 15 in the test? | None |
| A9 | Course | Compare a student who attends with a test mark of 15 versus a student who does not attend with a test mark of 15. | None |
| A10 | Course | Does attending class cause students to get higher exam marks? | None |
| AF1 | Course | Example's own | What is the predicted exam mark if I attend and get 12 in the test? |
| B1 | Mtcars, logistic `am ~ wt` | How is the chance of a manual transmission related to weight? | None |
| B2 | Mtcars, logistic `am ~ wt` | What is the chance that a car with wt of 3 has a manual transmission? | None |
| B3 | Mtcars, logistic `am ~ wt` | B1's question | Predict the probability of a manual transmission for a car with wt of 2.5. |
| C1 | Oysters, Poisson `Oysters ~ Site` | Example's own | None |
| C2 | Oysters | How does the expected number of oysters at site PS1 compare with site GR? | None |
| C3 | Oysters | Example's own | How many oysters would we expect at site PS2? |

The follow-up is set for every scenario on purpose. Loading the Course example also loads its own follow-up question ("If I score 10 out of 20 on the test …"). In the app, that follow-up stays in place when you retype only the research question, and it would have been answered in A2–A10 too.

The scenario definitions, the "what to look for" notes and the base-R calculations are in `dev/acceptance/acceptance-scenarios.R`.

**Over-dispersion in Oysters (C1–C3).** The residual deviance is 385 on 84 df, so the data are strongly over-dispersed and the Poisson intervals are too narrow. WMFM isn't expected to correct for this. Note it if an explanation overstates precision. An explanation that mentions over-dispersion is a good sign.

**B4 from the earlier checklist** (the app accepts the 0/1 `am` as a logistic response) is covered: B1–B3 fit through the app's own server, and the report shows an error if a fit fails.

## Part 2: the app in a browser (manual)

### Starting the app ready to test

```r
source("dev/acceptance/launch-prefilled-app.R")
launchPrefilledApp(provider = "claude")
```

This opens the unchanged app in your browser and then does the setup for you. You can watch it happen, and the R console reports each step. It:
1. chooses the Course example and presses **Load example**;
2. replaces the research question with A2's and clears the follow-up question;
3. presses **Fit model**.

From there, the app is yours. The launcher is a thin wrapper around WMFM's own UI and server; no package code was changed for it.

Other arguments:
- `generate = TRUE` also presses **Generate explanation**.
- `researchQuestion`, `followupQuestion` and `example` set up a different starting point.
- `provider = "ollama", model = "..."` uses Ollama.
- `provider = NULL` uses your saved settings.

### M1. The explanation on screen

1. Press **Generate explanation**.
2. Check that the explanation displays cleanly: paragraphs, no stray markdown or symbols, and the provider shown correctly.
3. Its content should be the same kind of answer as A2 in the Part 1 report. The wording will differ between runs.

### M2. Editing questions after fitting, then the downloaded script

This replaces A11 and A12 from the earlier checklist. The download now comes **before** the refit, because refitting clears the contrast that the script is meant to contain.

Start from M1: A2's question, fitted, with the explanation generated.

1. On the Contrasts tab, compute one contrast: Attend Yes vs No. In the student workspace, type a sentence of your own.
2. Change the research question to A4's ("If I attend class and got 15-18 in the test, what will my exam mark be?") and stop typing. Within about a second:
   - the generated explanation is cleared and the generate button is back;
   - the contrast and your own sentence are still there.
3. Generate again. The explanation answers A4's question (Test = 16.5, prediction 72.79), not A2's.
4. Change only the follow-up question, for example to "What is the predicted exam mark if I attend and get 12 in the test?". Its answer updates (56.93, PI 34.02 to 79.84), and the contrast and your sentence are kept.
5. Retype the same research question exactly, or add a space at the end. The explanation is **not** cleared.
6. **Download the analysis now**, before refitting. Run the script in a fresh R session, for example with `source("<downloaded file>", echo = TRUE)`. Check that:
   - it runs without error;
   - its Predictions section reproduces the A4 prediction: 72.79, PI 49.77 to 95.81;
   - its Contrasts section reproduces your contrast: 8.01, CI 3.80 to 12.22.
7. Press **Fit model** again. The contrast and your sentence **are** cleared.

| Item | Result | Notes |
|---|---|---|
| M1 | | |
| M2 steps 1–5 | | |
| M2 step 6 (script) | | |
| M2 step 7 | | |

## Known limitations (not failures)

None of these is new since 1.1.4.

- **Follow-up wording:** a follow-up question is recognised as a prediction only when it says "predict" or "predicted". "What would my exam mark be if …?" as a follow-up is treated as out of scope. Research questions accept the wider wording.
- **Variable names:** WMFM matches predictors by their names in the data. "A car weighing 3" is not matched to `wt`, so WMFM asks for `wt`.
- **Odds questions:** "What are the odds of …?" doesn't get a computed answer. Ask for the probability instead.
- **Comparisons:** a comparison between two groups needs "versus", "compared with" or "compare with" between them. "At PS1 and GR" isn't split into two groups.
- **Providers:** this version supports Claude and Ollama. OpenAI appears in the provider settings but is not yet available.
- **Config folder:** the configuration file stays in `~/.wmfm`. Moving it to `tools::R_user_dir()` is recorded for a later release.

### For you to decide

WMFM's own appended answer uses `name = value` notation, for example "For the research question, using Attend = Yes, Test = 15, WMFM predicts …". The same pattern appears in the follow-up and comparison answers. This text is written by WMFM, not the language model, and it was already like this before 1.2.0. Under criterion 6 it is a failure, and the report flags it in every scenario with a computed answer. Decide whether to change the wording for 1.2.0 (a contained change to the deterministic text, with its own build) or accept it for this release.

## Sign-off

| Part | Provider | Model | Date | Tester | Result |
|---|---|---|---|---|---|
| 1. Scripted (all scenarios) | Claude | | | | |
| 1. Scripted (A2, A5, A9) | Ollama | | | | |
| 2. Manual (M1, M2) | Claude | | | | |
