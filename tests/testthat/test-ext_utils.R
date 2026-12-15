test_that("insertFireDamageTable writes the default damage table when given none", {
  out <- as.character(insertFireDamageTable())

  expect_identical(out[[1L]], "FireDamageTable")
  expect_length(out, 4L + nrow(defaultFireDamageTable()) + 1L)
  expect_identical(out, as.character(insertFireDamageTable(defaultFireDamageTable())))
  ## each row is a percent of longevity, then the severity-tolerance difference
  expect_match(out[[5L]], "^[0-9]+%      -?[0-9]+$")
})

test_that(".landisTableLines writes whole numbers and decimals without an exponent", {
  df <- data.frame(
    EcoName = c("fire1", "fire2"),
    Max = c(1e5, 50),
    Mu = c(4, 4.5),
    Small = c(1e-5, 0.5),
    Code = factor(c("C1", "O1a"))
  )
  expect_identical(
    .landisTableLines(df, ints = "Max", sep = "  "),
    c("fire1  100000  4  0.00001  C1", "fire2  50  4.5  0.5  O1a")
  )
  expect_identical(.landisTableLines(df[0, ], ints = "Max"), character(0))
})

test_that(".landisTableLines refuses NA cells and fractions in whole-number columns", {
  df <- data.frame(EcoName = c("fire1", NA), Max = c(50.5, 50), Mu = c(4, NA))
  expect_error(
    .landisTableLines(df, ints = "Max", subject = "FireSizesTable"),
    paste0(
      "FireSizesTable that LANDIS-II would reject:\n",
      "  EcoName must not be NA: row 2\n",
      "  Max must be a whole number: row 1 (50.5)\n",
      "  Mu must not be NA: row 2"
    ),
    fixed = TRUE
  )
})
