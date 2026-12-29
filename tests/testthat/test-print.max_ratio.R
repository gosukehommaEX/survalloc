test_that("the ratios are printed rounded down", {
  x <- max_ratio(c(1.1, 1.25), 0.6)
  out <- capture.output(res <- withVisible(print(x)))
  expect_false(res$visible)
  expect_identical(res$value, x)
  # 1.5147 and 1.8633, 2.0809 and 2.6180
  expect_match(out, "0.6 +1.10 +1.51 +1.86", all = FALSE)
  expect_match(out, "0.6 +1.25 +2.08 +2.61", all = FALSE)
})
