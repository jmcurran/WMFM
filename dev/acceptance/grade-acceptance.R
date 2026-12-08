## Deterministic grading of saved acceptance results with WMFM's own grade().
## No language model is called: runModel(generateExplanation = FALSE) and
## grade(method = "deterministic"). Run from the package root:
##   Rscript dev/acceptance/grade-acceptance.R dev/acceptance/runs
## Writes dev/acceptance/runs/deterministic-grades.csv (mark out of 10 and the
## rubric dimensions that lost marks). The rubric is heuristic: use it to spot
## explanations worth reading closely, not as the acceptance verdict.
runsDir = commandArgs(TRUE)[1]
devtools::load_all(".", quiet = TRUE)

rows = list()
for (runDir in list.dirs(runsDir, recursive = FALSE)) {
  for (f in list.files(file.path(runDir, "results"), "\\.rds$", full.names = TRUE)) {
    r = readRDS(f)
    if (!identical(r$status, "ok") || !nzchar(r$explanation %||% "")) {
      rows[[length(rows) + 1]] = data.frame(run = basename(runDir), id = r$id,
        mark = NA_real_, note = paste("no explanation:", r$status))
      next
    }
    spec = loadExampleSpec(r$example)
    m = suppressMessages(suppressWarnings(runModel(
      data = spec$data, formula = as.formula(r$formula), modelType = r$modelType,
      dataContext = spec$dataContext, researchQuestion = r$researchQuestion,
      followupQuestion = if (nzchar(r$followupQuestion)) r$followupQuestion else NULL,
      generateExplanation = FALSE, printOutput = FALSE)))
    g = tryCatch(grade(m, explanation = r$explanation, method = "deterministic"),
      error = function(e) e)
    if (inherits(g, "error")) {
      rows[[length(rows) + 1]] = data.frame(run = basename(runDir), id = r$id,
        mark = NA_real_, note = paste("grade error:", conditionMessage(g)))
      next
    }
    rows[[length(rows) + 1]] = data.frame(run = basename(runDir), id = r$id,
      mark = g$scores$mark, note = paste(with(g$scores$metricSummary,
        label[!is.na(marksLost) & marksLost > 0]), collapse = "; "))
  }
}
out = do.call(rbind, rows)
print(out, row.names = FALSE)
write.csv(out, file.path(runsDir, "deterministic-grades.csv"), row.names = FALSE)
