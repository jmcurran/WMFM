test_that("every category gets a colour, without warnings", {
  values = c("yes", "no", "mixed", "(missing)", "a much longer category label")

  expect_no_warning(
    colours <- makeWmfmDeterministicCategoryColors(values)
  )

  expect_setequal(names(colours), values)
  expect_false(anyNA(colours))
  expect_true(all(grepl("^#[0-9A-F]{6}$", colours)))
  expect_identical(unname(colours["(missing)"]), "#D9D9D9")
})

test_that("a category's colour does not depend on the other categories", {
  first = makeWmfmDeterministicCategoryColors(c("yes", "no"))
  second = makeWmfmDeterministicCategoryColors(c("mixed", "no", "maybe", "yes"))

  expect_identical(first[["yes"]], second[["yes"]])
  expect_identical(first[["no"]], second[["no"]])
  expect_false(identical(first[["yes"]], first[["no"]]))
})
