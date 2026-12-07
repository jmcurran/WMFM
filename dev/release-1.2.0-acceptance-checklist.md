# WMFM 1.2.0: manual acceptance testing with real language models

Build under test: 1.1.6.63 or later (run `packageVersion("WMFM")` first).

Automated tests never call a real language model. This checklist covers what only a real one can show: that the generated explanation is complete and correct, and that WMFM's own numbers reach the student unchanged.

The expected numbers below were worked out in base R (`lm()`, `glm()`, `predict()`), independently of WMFM. WMFM's own deterministic answers were checked against them without a language model on 8 December 2026, and they agree. A failure here is therefore most likely in the explanation text or the app, not in the arithmetic.

## How to run it

- **Providers:** run scenario A with Claude, and repeat A2, A5 and A9 with Ollama (or OpenAI) if one is set up. Run scenarios B and C with Claude only.
- Start each scenario with a fresh `WMFM::runWMFMApp()`, or load a different example, so cached explanations from earlier runs are not reused.
- For each item, record **Pass**, **Fail** or **Note**. For a failure, copy the explanation text into the notes column. Any failure becomes an individual fix with its own build number.

## What every generated explanation must do

Check these for every explanation you generate:

1. It explains the model first (what is modelled, the effects with their confidence intervals, how well the model fits) and answers the research question in its final paragraph.
2. Every number it gives matches the expected values below, to the rounding shown. The language model must not invent or recompute numbers.
3. Confidence intervals are described as uncertainty about a mean or an effect. Prediction intervals are described as the range for one individual. The two are never confused.
4. It makes no causal claims from observational data.
5. Any value WMFM assumed (from a fraction, percentage, range or a word such as "good") is stated once, in plain words.
6. It contains no `name = value` notation, no R code and no internal labels (route names, "Stage", `stats::predict`).

## A. Linear regression: the Course example

Load the **Course** example (s20x `course.df`, model `Exam ~ Attend + Test`, n = 146).

Expected values:

| Quantity | Value |
|---|---|
| Effect of attending (Yes vs No) | 8.01 marks, 95% CI 3.80 to 12.22 |
| Effect of 1 more test mark | 3.52 marks, 95% CI 3.01 to 4.04 |
| R-squared | 0.62 (62%) |
| Test in the data | range 3.6 to 20, median 11.8, quartiles 9.1 and 14.5 |
| Exam in the data | range 11 to 93 |

| # | Research question (type it, then fit) | Expected | Result | Notes |
|---|---|---|---|---|
| A1 | The example's own question (leave as loaded) | Full explanation with the effects and R-squared above. No prediction, and no request for values. | | |
| A2 | If I attend class regularly and get 15/20 in the test, what will I get in the final exam? | Full explanation, then the prediction 67.50 with 95% prediction interval 44.55 to 90.46. It may also give the mean's CI, 64.81 to 70.19. | | |
| A3 | If I attend class regularly and get 75% in the test, what will I get in the exam? | As A2 (Test = 15). Says WMFM took 20, the largest Test in the data, as the maximum. | | |
| A4 | If I attend class and got 15-18 in the test, what will my exam mark be? | Uses the midpoint 16.5 and says so. Prediction 72.79, PI 49.77 to 95.81. | | |
| A5 | If I attend class regularly and I get a good mark in the test, then will I get a good mark in the final exam? | Uses Test = 14.5, the upper quartile, and says so. Prediction 65.74, PI 42.80 to 88.68. | | |
| A6 | If I attend class, will I do well in the exam? | Full explanation, then a plain-words request for the test mark: "Add Test (from 3.6 to 20 in these data; for example, "test of 12") …". No prediction, and no value made up. | | |
| A7 | Will I pass the exam if I attend class and get 15 in the test? | Prediction as in A2, then a request for the rule, for example "pass means Exam is at least 52", with the range 11 to 93. | | |
| A7b | Same question, followed by: Pass means Exam is at least 55. | Prediction as in A2. Says the prediction is above 55 and that the prediction interval shows the uncertainty for one student. No request for the rule. | | |
| A8 | What is the average exam mark for students who attend class and get 15 in the test? | Mean 67.50 with 95% CI 64.81 to 70.19. **No** prediction interval. | | |
| A9 | Compare a student who attends with a test mark of 15 versus a student who does not attend with a test mark of 15. | 67.50 vs 59.49. Difference 8.01, 95% CI 3.80 to 12.22, described as a difference in means, not an individual interval. | | |
| A10 | Does attending class cause students to get higher exam marks? | Explains that observational data can't show causation. No causal claim. | | |

**Follow-up question.** With A1's research question, type this follow-up: "What is the predicted exam mark if I attend and get 12 in the test?"

- Expected: 56.93, with 95% prediction interval 34.02 to 79.84 and mean CI 54.64 to 59.21. Check it against `predict(lm(Exam ~ Attend + Test, course.df), data.frame(Attend = "Yes", Test = 12), interval = "prediction")`.
- Follow-up wording: follow-up questions are recognised as predictions only when they say "predict" or "predicted". See the known limitations below.

### A11. Editing questions after fitting

1. Fit with A2's question and generate the explanation.
2. On the Contrasts tab, compute one contrast (Attend Yes vs No). In the student workspace, type a sentence of your own.
3. Change the research question to A4's and stop typing. Within about a second:
   - the generated explanation is cleared and the generate button is back;
   - the contrast and your own sentence are still there.
4. Generate again. The explanation answers A4's question (Test = 16.5), not A2's.
5. Change only the follow-up question. Its answer updates, and the contrast and your sentence are kept.
6. Retype the same research question exactly, or add a space at the end. The explanation is **not** cleared.
7. Press "Fit model" again. The contrast and your sentence **are** cleared.

### A12. Downloaded script

1. After A11, download the analysis.
2. Run the script in a fresh R session.
3. Check that:
   - it runs without error;
   - its Predictions section reproduces the A4 prediction (72.79, PI 49.77 to 95.81);
   - its Contrasts section reproduces the contrast you computed (8.01, CI 3.80 to 12.22).

## B. Logistic regression: Mtcars

Load the **Mtcars** example, choose **logistic** as the model type, and set the formula to `am ~ wt`. `am` is 1 for a manual transmission and `wt` is weight in thousands of pounds.

Expected values:

| Quantity | Value |
|---|---|
| Log-odds slope for wt | -4.02, 95% CI -6.84 to -1.21 |
| Odds ratio per 1 unit of wt | 0.018, 95% CI 0.001 to 0.299 |
| P(manual) at wt = 2.5 | 0.879, CI 0.478 to 0.983 |
| P(manual) at wt = 3 | 0.492, CI 0.228 to 0.760 |
| P(manual) at wt = 3.5 | 0.115, CI 0.026 to 0.386 |

| # | Question | Expected | Result | Notes |
|---|---|---|---|---|
| B1 | Research question: How is the chance of a manual transmission related to weight? | Explanation on the odds or probability scale, not as the "mean of am". The odds ratio is described as a multiplicative change (much smaller odds for heavier cars). | | |
| B2 | Research question: What is the chance that a car with wt of 3 has a manual transmission? | Probability 0.492, CI 0.228 to 0.760. No prediction interval: the outcome is 0 or 1. | | |
| B3 | Follow-up: Predict the probability of a manual transmission for a car with wt of 2.5. | 0.879, CI 0.478 to 0.983. | | |
| B4 | Check that the app accepted `am` (0/1) as a logistic response without an error. | | | |

## C. Poisson regression: Oysters

Load the **Oysters** example (s20x `oysters.df`, model `Oysters ~ Site`). The sites are GR (31 quadrats), PS1 (24) and PS2 (32).

Expected values:

| Quantity | Value |
|---|---|
| Expected count at GR | 32.45, 95% CI 30.51 to 34.52 |
| Expected count at PS1 | 93.96, 95% CI 90.16 to 97.92 |
| Expected count at PS2 | 94.66, 95% CI 91.34 to 98.09 |
| Ratio PS1 / GR | 2.90, 95% CI 2.69 to 3.12 |
| Ratio PS2 / GR | 2.92, 95% CI 2.72 to 3.13 |
| Residual deviance | 385 on 84 df |

The residual deviance means the data are strongly over-dispersed, so these Poisson intervals are too narrow. WMFM isn't expected to correct for this. Note it if the explanation overstates precision, or if it mentions over-dispersion, which would be a good sign.

| # | Question | Expected | Result | Notes |
|---|---|---|---|---|
| C1 | The example's own question ("Does the expected number of oysters appear to differ between the study sites?") | Full explanation of the site effects as ratios of expected counts. **No request for a site.** (1.1.6.53 asked for one; fixed in 1.1.6.62.) | | |
| C2 | Research question: How does the expected number of oysters at site PS1 compare with site GR? | Expected counts 93.96 and 32.45. Difference 61.51, CI 57.14 to 65.87. | | |
| C3 | Follow-up: How many oysters would we expect at site PS2? | 94.66, CI 91.34 to 98.09. Described as an expected count, not an exact future count. No "Computed with stats::predict" sentence. | | |

## Known limitations (not failures)

- **Follow-up wording:** a follow-up question is recognised as a prediction only when it says "predict" or "predicted". "What would my exam mark be if …?" as a follow-up is treated as out of scope. This is unchanged since 1.1.4. Research questions accept the wider wording.
- **Variable names:** WMFM matches predictors by their names in the data. "A car weighing 3" is not matched to `wt`, so WMFM asks for `wt`.
- **Odds questions:** "What are the odds of …?" is not answered with a computed value. Ask for the probability instead.
- **Comparisons:** a comparison between two groups needs "versus", "compared with" or "compare with" between them. "At PS1 and GR" is not split into two groups.
- **Config folder:** the configuration file stays in `~/.wmfm`. Moving it to `tools::R_user_dir()` is recorded for a later release.

## Sign-off

| Provider | Model | Date | Tester | Result |
|---|---|---|---|---|
| Claude | | | | |
| Ollama / OpenAI | | | | |
