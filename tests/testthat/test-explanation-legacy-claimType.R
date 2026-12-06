testthat::test_that("getLegacyExplanationClaimTypePriority exposes the compatibility precedence", {
  priority = getLegacyExplanationClaimTypePriority()

  testthat::expect_identical(
    names(priority),
    c("researchQuestion", "answer", "typicalCase", "effect", "comparison", "uncertainty", "scale")
  )
  testthat::expect_identical(
    unname(priority),
    c("researchQuestion", "answer", "baseline", "mainEffect", "comparison", "uncertainty", "scale")
  )
})


testthat::test_that("deriveLegacyExplanationClaimType uses explicit priority for multi-tag sentences", {
  testthat::expect_identical(
    deriveLegacyExplanationClaimType(c("effect", "comparison", "answer")),
    "answer"
  )
  testthat::expect_identical(
    deriveLegacyExplanationClaimType(c("typicalCase", "effect", "uncertainty")),
    "baseline"
  )
  testthat::expect_identical(
    deriveLegacyExplanationClaimType(c("comparison", "uncertainty", "scale")),
    "comparison"
  )
  testthat::expect_identical(
    deriveLegacyExplanationClaimType(c("uncertainty", "scale")),
    "uncertainty"
  )
  testthat::expect_identical(
    deriveLegacyExplanationClaimType(c("researchQuestion", "answer", "effect")),
    "researchQuestion"
  )
  testthat::expect_identical(
    deriveLegacyExplanationClaimType(character(0)),
    "general"
  )
})
