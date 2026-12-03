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

## targets 1.12.0 stores a target's command as an `expression`, which is neither a call nor a
## pairlist.
test_that(".strip_covr() descends into an expression", {
  plain <- as.expression(list(str2lang("x <- 1"), str2lang("f(x)")))
  new <- as.expression(list(
    str2lang('if (TRUE) { .Call(covr:::covr_count, "a"); x <- 1 }'),
    str2lang('f(if (TRUE) { .Call(covr:::covr_count, "b"); x })')
  ))
  expect_identical(.strip_covr(new), plain)
  expect_identical(.strip_covr(plain), plain)
})
