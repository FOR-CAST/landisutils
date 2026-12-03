test_that("calibrate_original_fire() refuses to run rather than returning a no-op result", {
  expect_error(calibrate_original_fire(), "is not yet implemented")
  expect_error(calibrate_original_fire(itermax = 10), "calibrate_dynamic_fire")
})

test_that("calibrate_original_fire() stays unexported until it does something", {
  expect_false("calibrate_original_fire" %in% getNamespaceExports("landisutils"))
})
