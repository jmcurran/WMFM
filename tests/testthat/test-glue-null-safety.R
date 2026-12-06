test_that("every glue() call in the package turns NULL values into empty text", {
  sourceDir = findPackageRootForSourceTests()
  testthat::skip_if(is.na(sourceDir), "Package source tree is not available")

  unsafe = character(0)
  for (path in list.files(file.path(sourceDir, "R"), pattern = "[.]R$", full.names = TRUE)) {
    parseData = utils::getParseData(parse(path, keep.source = TRUE))
    glueCalls = parseData[parseData$token == "SYMBOL_FUNCTION_CALL" & parseData$text == "glue", ]
    for (i in seq_len(nrow(glueCalls))) {
      callId = parseData$parent[parseData$id == parseData$parent[parseData$id == glueCalls$id[i]]]
      if (!grepl(".null", utils::getParseText(parseData, callId), fixed = TRUE)) {
        unsafe = c(unsafe, paste0(basename(path), ":", glueCalls$line1[i]))
      }
    }
  }

  # By default glue() returns character(0) when any value is NULL, which once
  # emptied the whole model summary from the explanation prompt.
  expect_identical(unsafe, character(0))
})
