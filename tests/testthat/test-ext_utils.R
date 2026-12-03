test_that("insertFireDamageTable writes the default damage table when given none", {
  out <- as.character(insertFireDamageTable())

  expect_identical(out[[1L]], "FireDamageTable")
  expect_length(out, 4L + nrow(defaultFireDamageTable()) + 1L)
  expect_identical(out, as.character(insertFireDamageTable(defaultFireDamageTable())))
  ## each row is a percent of longevity, then the severity-tolerance difference
  expect_match(out[[5L]], "^[0-9]+%      -?[0-9]+$")
})
