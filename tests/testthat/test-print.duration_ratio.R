test_that("the ratios are printed", {
  x <- call_with(duration_ratio, phase3, r = 2, kappa = c(1, 1.125))
  out <- capture.output(res <- withVisible(print(x)))
  expect_false(res$visible)
  expect_identical(res$value, x)
  expect_match(out, "2 1.125 +27.88 1.020", all = FALSE)
})
