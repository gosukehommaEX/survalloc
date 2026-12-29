test_that("the times are printed", {
  x <- call_with(interim_time, phase3, r = 3)
  out <- capture.output(res <- withVisible(print(x)))
  expect_false(res$visible)
  expect_identical(res$value, x)
  expect_match(out, "3 +0.50 +15.80 +15.91 +\\+0.11", all = FALSE)
})
