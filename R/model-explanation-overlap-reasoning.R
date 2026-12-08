#' Remove reasoning from overlapping confidence intervals
#'
#' Whether two separate confidence intervals overlap is not a valid test of a
#' difference between groups: intervals can overlap when the difference is
#' clearly non-zero, and the direct comparison with its own interval is the
#' right evidence. The prompt asks the language model not to reason this way;
#' this removes what it writes anyway.
#'
#' A sentence is affected when it talks about intervals (or ranges) and their
#' overlap or separation. When that is in a clause joined to the rest of the
#' sentence (", and the intervals do not overlap"), only that clause is
#' removed, so the comparison it was attached to is kept. Otherwise the
#' sentence is removed.
#'
#' @param text Character scalar explanation text from the language model.
#'
#' @return Character scalar.
#' @keywords internal
#' @noRd
removeIntervalOverlapReasoning = function(text) {
  text = as.character(text %||% "")
  if (length(text) != 1L || !nzchar(trimws(text))) {
    return(text)
  }

  overlapCue = paste0(
    "\\b(?:overlap\\w*|non-overlapping|(?:well|far|clearly|stay|stays|kept|lie|lies)\\s+apart|",
    "(?:clearly|well|fully|completely)\\s+separated?|separate from each other|do not touch|don't touch)\\b"
  )
  intervalCue = "\\b(?:intervals?|ranges?)\\b"
  isOverlapReasoning = function(piece) {
    grepl(overlapCue, piece, ignore.case = TRUE, perl = TRUE) &&
      grepl(intervalCue, piece, ignore.case = TRUE, perl = TRUE)
  }

  paragraphs = strsplit(text, "\n\\s*\n", perl = TRUE)[[1]]
  paragraphs = vapply(paragraphs, function(paragraph) {
    sentences = strsplit(trimws(paragraph), "(?<=[.!?])\\s+", perl = TRUE)[[1]]
    sentences = vapply(sentences, function(sentence) {
      if (!isOverlapReasoning(sentence)) {
        return(sentence)
      }

      # Try to drop only the joined clause that carries the overlap reasoning.
      clauseBreak = "(?:,|;)\\s+(?:and|so|while|with|which|since|as|because)?\\s*"
      starts = gregexpr(clauseBreak, sentence, perl = TRUE)[[1]]
      if (starts[[1]] > 0) {
        for (start in rev(as.integer(starts))) {
          head = substr(sentence, 1L, start - 1L)
          tail = substr(sentence, start, nchar(sentence))
          if (isOverlapReasoning(tail) && !isOverlapReasoning(head) &&
              !grepl(",|;", sub("^(?:,|;)", "", tail), perl = TRUE)) {
            ending = regmatches(sentence, regexpr("[.!?]$", sentence))
            return(paste0(trimws(head), if (length(ending)) ending else "."))
          }
        }
      }

      ""
    }, character(1), USE.NAMES = FALSE)
    trimws(paste(sentences[nzchar(sentences)], collapse = " "))
  }, character(1), USE.NAMES = FALSE)

  paste(paragraphs[nzchar(paragraphs)], collapse = "\n\n")
}
