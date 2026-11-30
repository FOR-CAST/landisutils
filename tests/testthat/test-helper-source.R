## The instrumented code is built with str2lang(): a literal `covr:::` anywhere under tests/ makes
## R CMD check report covr as an undeclared dependency.
test_that(".strip_covr() removes both forms of covr's statement counter", {
  plain <- str2lang("{ x <- 1; y <- x + 1 }")
  old <- str2lang('{ { covr:::count("a"); x <- 1 }; { covr:::count("b"); y <- x + 1 } }')
  new <- str2lang(paste(
    '{ if (TRUE) { .Call(covr:::covr_count, "a"); x <- 1 };',
    'if (TRUE) { .Call(covr:::covr_count, "b"); y <- x + 1 } }'
  ))
  expect_identical(.strip_covr(old), plain)
  expect_identical(.strip_covr(new), plain)
  expect_identical(.strip_covr(plain), plain)
})
