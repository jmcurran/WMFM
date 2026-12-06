testthat::test_that("no top-level function is defined in more than one R file", {
  rDir = findWmfmProjectFile("R")
  testthat::skip_if(is.null(rDir) || !dir.exists(rDir), "package source not available")

  files = list.files(rDir, pattern = "[.][Rr]$", full.names = TRUE)
  definitions = do.call(rbind, lapply(files, function(path) {
    exprs = parse(path, keep.source = FALSE)
    names = vapply(exprs, function(e) {
      if (is.call(e) && as.character(e[[1]]) %in% c("=", "<-") && is.name(e[[2]])) {
        as.character(e[[2]])
      } else {
        NA_character_
      }
    }, character(1))
    names = names[!is.na(names)]
    data.frame(name = names, file = rep(basename(path), length(names)))
  }))

  duplicated = unique(definitions$name[duplicated(definitions$name)])
  details = vapply(duplicated, function(n) {
    paste0(n, " (", paste(definitions$file[definitions$name == n], collapse = ", "), ")")
  }, character(1))

  testthat::expect(length(duplicated) == 0, paste("Defined more than once:", paste(details, collapse = "; ")))
})
