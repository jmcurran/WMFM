# Acceptance-test scenarios for WMFM 1.2.0 (developer only; not part of the
# package). Sourced by acceptance-harness.R.
#
# Each scenario says what a student would do in the app: load an example, set
# the model type and formula, type a research question and (optionally) a
# follow-up question. `researchQuestion = NULL` or `followupQuestion = NULL`
# keeps the question the example loads with; `followupQuestion = ""` clears it,
# as a student would by deleting the text.
#
# The expected values are computed here with lm(), glm() and predict() on the
# original data, independently of WMFM. They use the same interval methods
# that WMFM documents: t intervals for linear models, and Wald intervals on
# the link scale, transformed back, for logistic and Poisson models. A
# difference between two expected counts uses the delta method on the
# response scale.

# ---------------------------------------------------------------------------
# Independent reference calculations
# ---------------------------------------------------------------------------

acceptanceReferenceModels = function() {
  courseData = s20x::course.df
  oysterData = s20x::oysters.df

  list(
    course = stats::lm(Exam ~ Attend + Test, data = courseData),
    manual = stats::glm(am ~ wt, family = stats::binomial, data = datasets::mtcars),
    oysters = stats::glm(Oysters ~ Site, family = stats::poisson, data = oysterData)
  )
}

# One row of expected values.
expectedRow = function(key, label, estimate, lower = NA_real_, upper = NA_real_) {
  data.frame(
    key = key,
    label = label,
    estimate = unname(estimate),
    lower = unname(lower),
    upper = unname(upper),
    stringsAsFactors = FALSE
  )
}

# No values.
emptyValueRows = function() {
  data.frame(key = character(0), label = character(0), estimate = numeric(0),
             lower = numeric(0), upper = numeric(0), stringsAsFactors = FALSE)
}

# Expected mean (with CI) and, for a linear model, the prediction interval.
# `prefix` is "rq" for the research question or "fu" for the follow-up.
expectedPrediction = function(fit, newdata, prefix, includePredictionInterval = TRUE) {
  if (inherits(fit, "glm")) {
    linkPrediction = stats::predict(fit, newdata = newdata, type = "link", se.fit = TRUE)
    z = stats::qnorm(0.975)
    inverseLink = fit$family$linkinv
    return(expectedRow(
      key = paste0(prefix, ".mean"),
      label = "Expected value, 95% confidence interval",
      estimate = inverseLink(linkPrediction$fit),
      lower = inverseLink(linkPrediction$fit - z * linkPrediction$se.fit),
      upper = inverseLink(linkPrediction$fit + z * linkPrediction$se.fit)
    ))
  }

  meanInterval = stats::predict(fit, newdata = newdata, interval = "confidence")
  rows = expectedRow(
    key = paste0(prefix, ".mean"),
    label = "Expected value, 95% confidence interval for the mean",
    estimate = meanInterval[1, "fit"],
    lower = meanInterval[1, "lwr"],
    upper = meanInterval[1, "upr"]
  )

  if (isTRUE(includePredictionInterval)) {
    individualInterval = stats::predict(fit, newdata = newdata, interval = "prediction")
    rows = rbind(rows, expectedRow(
      key = paste0(prefix, ".individual"),
      label = "Prediction, 95% prediction interval for one individual",
      estimate = individualInterval[1, "fit"],
      lower = individualInterval[1, "lwr"],
      upper = individualInterval[1, "upr"]
    ))
  }

  rows
}

# Expected comparison of two profiles, as WMFM reports it: the second profile
# minus the first.
expectedComparison = function(fit, firstProfile, secondProfile) {
  z = stats::qnorm(0.975)
  newdata = rbind(firstProfile, secondProfile)
  X = stats::model.matrix(stats::delete.response(stats::terms(fit)), newdata,
                          xlev = fit$xlevels)
  beta = stats::coef(fit)
  V = stats::vcov(fit)

  if (inherits(fit, "glm")) {
    means = as.vector(fit$family$linkinv(X %*% beta))
    # d(mu2 - mu1)/d(beta) for a log or logit link, via the chain rule.
    muEta = fit$family$mu.eta(as.vector(X %*% beta))
    gradient = muEta[2] * X[2, ] - muEta[1] * X[1, ]
    difference = means[2] - means[1]
    se = sqrt(as.numeric(t(gradient) %*% V %*% gradient))
    lower = difference - z * se
    upper = difference + z * se
  } else {
    means = as.vector(X %*% beta)
    contrast = X[2, ] - X[1, ]
    difference = sum(contrast * beta)
    se = sqrt(as.numeric(t(contrast) %*% V %*% contrast))
    critical = stats::qt(0.975, df = fit$df.residual)
    lower = difference - critical * se
    upper = difference + critical * se
  }

  rbind(
    expectedRow("cmp.first", "Expected value, first profile", means[1]),
    expectedRow("cmp.second", "Expected value, second profile", means[2]),
    expectedRow("cmp.difference", "Second minus first, 95% confidence interval",
                difference, lower, upper)
  )
}

# Model-level reference values shown with every scenario of a group. These are
# for reading the explanation; WMFM's own versions are not extracted.
acceptanceModelReference = function(group, models = acceptanceReferenceModels()) {
  z = stats::qnorm(0.975)

  if (identical(group, "A")) {
    fit = models$course
    ci = stats::confint(fit)
    return(rbind(
      expectedRow("ref.attend", "Effect of attending (Yes vs No), 95% CI",
                  stats::coef(fit)[["AttendYes"]], ci["AttendYes", 1], ci["AttendYes", 2]),
      expectedRow("ref.test", "Effect of 1 more test mark, 95% CI",
                  stats::coef(fit)[["Test"]], ci["Test", 1], ci["Test", 2]),
      expectedRow("ref.r2", "R-squared", summary(fit)$r.squared)
    ))
  }

  if (identical(group, "B")) {
    fit = models$manual
    estimate = stats::coef(fit)[["wt"]]
    se = sqrt(stats::vcov(fit)["wt", "wt"])
    return(rbind(
      expectedRow("ref.slope", "Log-odds slope for wt, 95% Wald CI",
                  estimate, estimate - z * se, estimate + z * se),
      expectedRow("ref.oddsratio", "Odds ratio per 1 unit of wt, 95% CI",
                  exp(estimate), exp(estimate - z * se), exp(estimate + z * se))
    ))
  }

  fit = models$oysters
  rows = list()
  for (site in c("GR", "PS1", "PS2")) {
    rows[[length(rows) + 1]] = transform(
      expectedPrediction(fit, data.frame(Site = site), "ref"),
      key = paste0("ref.count.", site),
      label = paste("Expected count at", site, "95% CI")
    )
  }
  for (site in c("PS1", "PS2")) {
    term = paste0("Site", site)
    estimate = stats::coef(fit)[[term]]
    se = sqrt(stats::vcov(fit)[term, term])
    rows[[length(rows) + 1]] = expectedRow(
      paste0("ref.ratio.", site), paste0("Ratio ", site, " / GR, 95% CI"),
      exp(estimate), exp(estimate - z * se), exp(estimate + z * se)
    )
  }
  rows[[length(rows) + 1]] = expectedRow(
    "ref.deviance",
    sprintf("Residual deviance (on %d df): over-dispersed", fit$df.residual),
    fit$deviance
  )
  do.call(rbind, rows)
}

# ---------------------------------------------------------------------------
# Scenarios
# ---------------------------------------------------------------------------

acceptanceScenarios = function() {
  models = acceptanceReferenceModels()
  course = models$course
  manual = models$manual
  oysters = models$oysters

  courseProfile = function(attend, test) {
    data.frame(Attend = factor(attend, levels = levels(s20x::course.df$Attend)), Test = test)
  }
  siteProfile = function(site) {
    data.frame(Site = factor(site, levels = levels(s20x::oysters.df$Site)))
  }

  courseExample = list(example = "Course", modelType = "lm", formula = "Exam ~ Attend + Test")
  manualExample = list(example = "Mtcars", modelType = "logistic", formula = "am ~ wt")
  oystersExample = list(example = "Oysters", modelType = "poisson", formula = "Oysters ~ Site")

  scenario = function(id, base, title, researchQuestion, followupQuestion, lookFor,
                      expected = NULL) {
    c(
      list(id = id, group = substr(id, 1, 1), title = title),
      base,
      list(
        researchQuestion = researchQuestion,
        followupQuestion = followupQuestion,
        lookFor = lookFor,
        expected = expected
      )
    )
  }

  list(
    scenario(
      "A1", courseExample, "The example's own questions, as loaded",
      NULL, NULL,
      c(
        "Full explanation with the effects and R-squared in the reference table. No request for values.",
        "The research question asks about a tendency, so it gets no prediction of its own.",
        "The example also loads a follow-up question (Test = 10, attends): its answer is the prediction in the table."
      ),
      expectedPrediction(course, courseProfile("Yes", 10), "fu")
    ),
    scenario(
      "A2", courseExample, "Prediction for one student",
      "If I attend class regularly and get 15/20 in the test, what will I get in the final exam?", "",
      c(
        "Full explanation, then the prediction with its 95% prediction interval.",
        "It may also give the confidence interval for the mean; if it does, it must not confuse the two."
      ),
      expectedPrediction(course, courseProfile("Yes", 15), "rq")
    ),
    scenario(
      "A3", courseExample, "Test mark given as a percentage",
      "If I attend class regularly and get 75% in the test, what will I get in the exam?", "",
      c(
        "As A2 (Test = 15).",
        "Says that WMFM took 20, the largest Test in the data, as the maximum."
      ),
      expectedPrediction(course, courseProfile("Yes", 15), "rq")
    ),
    scenario(
      "A4", courseExample, "Test mark given as a range",
      "If I attend class and got 15-18 in the test, what will my exam mark be?", "",
      "Uses the midpoint 16.5 and says so.",
      expectedPrediction(course, courseProfile("Yes", 16.5), "rq")
    ),
    scenario(
      "A5", courseExample, "Test mark given as a word (\"good\")",
      "If I attend class regularly and I get a good mark in the test, then will I get a good mark in the final exam?", "",
      "Uses Test = 14.5, the upper quartile, and says so.",
      expectedPrediction(course, courseProfile("Yes", 14.5), "rq")
    ),
    scenario(
      "A6", courseExample, "Test mark missing",
      "If I attend class, will I do well in the exam?", "",
      c(
        "Full explanation, then a plain-words request for the test mark (Test is 3.6 to 20 in these data).",
        "No prediction, and no value made up."
      )
    ),
    scenario(
      "A7", courseExample, "Pass question without a cutoff",
      "Will I pass the exam if I attend class and get 15 in the test?", "",
      c(
        "Prediction as in A2, then a request for the rule, for example \"pass means Exam is at least 52\", with the range of Exam (11 to 93).",
        "WMFM does not choose a cutoff itself."
      ),
      expectedPrediction(course, courseProfile("Yes", 15), "rq")
    ),
    scenario(
      "A7b", courseExample, "Pass question with a stated cutoff",
      "Will I pass the exam if I attend class and get 15 in the test? Pass means Exam is at least 55.", "",
      c(
        "Prediction as in A2. Says the prediction is above 55, and that the prediction interval shows the uncertainty for one student.",
        "No request for the rule."
      ),
      expectedPrediction(course, courseProfile("Yes", 15), "rq")
    ),
    scenario(
      "A8", courseExample, "Average for a group of students",
      "What is the average exam mark for students who attend class and get 15 in the test?", "",
      "The mean with its 95% confidence interval. No prediction interval.",
      expectedPrediction(course, courseProfile("Yes", 15), "rq", includePredictionInterval = FALSE)
    ),
    scenario(
      "A9", courseExample, "Comparison of two students",
      "Compare a student who attends with a test mark of 15 versus a student who does not attend with a test mark of 15.", "",
      c(
        "Both expected marks and their difference (8.01 in size), with its 95% confidence interval.",
        "The interval is described as uncertainty about a difference in means, not as an interval for an individual."
      ),
      expectedComparison(course, courseProfile("Yes", 15), courseProfile("No", 15))
    ),
    scenario(
      "A10", courseExample, "Causal question",
      "Does attending class cause students to get higher exam marks?", "",
      "Explains that observational data can't show causation. No causal claim."
    ),
    scenario(
      "AF1", courseExample, "Follow-up prediction",
      NULL, "What is the predicted exam mark if I attend and get 12 in the test?",
      c(
        "The example's research question is answered as in A1.",
        "The follow-up is answered in its own paragraph: the prediction and its prediction interval (and possibly the mean's CI)."
      ),
      expectedPrediction(course, courseProfile("Yes", 12), "fu")
    ),
    scenario(
      "B1", manualExample, "Logistic: relationship",
      "How is the chance of a manual transmission related to weight?", "",
      c(
        "Explained on the odds or probability scale, not as the \"mean of am\".",
        "The odds ratio is described as a multiplicative change (much smaller odds for heavier cars)."
      )
    ),
    scenario(
      "B2", manualExample, "Logistic: probability at a given weight",
      "What is the chance that a car with wt of 3 has a manual transmission?", "",
      "The probability with its confidence interval. No prediction interval: the outcome is 0 or 1.",
      expectedPrediction(manual, data.frame(wt = 3), "rq")
    ),
    scenario(
      "B3", manualExample, "Logistic: follow-up probability",
      "How is the chance of a manual transmission related to weight?",
      "Predict the probability of a manual transmission for a car with wt of 2.5.",
      c(
        "Research question answered as in B1.",
        "The follow-up gives the probability with its confidence interval."
      ),
      expectedPrediction(manual, data.frame(wt = 2.5), "fu")
    ),
    scenario(
      "C1", oystersExample, "Poisson: the example's own question",
      NULL, "",
      c(
        "Full explanation of the site effects as ratios of expected counts.",
        "No request for a site.",
        "Over-dispersion: note it if the explanation overstates precision, or if it mentions over-dispersion (a good sign)."
      )
    ),
    scenario(
      "C2", oystersExample, "Poisson: comparison of two sites",
      "How does the expected number of oysters at site PS1 compare with site GR?", "",
      "Both expected counts and their difference, with its 95% confidence interval, described as expected counts.",
      expectedComparison(oysters, siteProfile("PS1"), siteProfile("GR"))
    ),
    scenario(
      "C3", oystersExample, "Poisson: follow-up expected count",
      NULL, "How many oysters would we expect at site PS2?",
      c(
        "The expected count with its confidence interval, described as an expected count, not an exact future count.",
        "No \"Computed with stats::predict\" sentence."
      ),
      expectedPrediction(oysters, siteProfile("PS2"), "fu")
    )
  )
}
