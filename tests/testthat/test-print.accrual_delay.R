test_that("the multipliers after the delay are printed", {
  x <- call_with(accrual_delay, phase3, r = 2, delay = c(0, 3))
  out <- capture.output(res <- withVisible(print(x)))
  expect_false(res$visible)
  expect_identical(res$value, x)
  expect_match(out, "2 +3 +1.163 +1.228 +1.155", all = FALSE)
})
