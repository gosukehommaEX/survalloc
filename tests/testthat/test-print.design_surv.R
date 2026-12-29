test_that("the design is printed and returned invisibly", {
  x <- call_with(design_surv, phase3, r = c(1, 2), kappa = c(1, 1.125))
  out <- capture.output(res <- withVisible(print(x)))
  expect_false(res$visible)
  expect_identical(res$value, x)
  expect_match(out, "Hazard ratio +: 0.7", all = FALSE)
  expect_match(out, "schoenfeld", all = FALSE)
  # Rounded up: events 331, 384 patients in each arm of the 1:1 trial
  expect_match(out, "1 1.000 +331 +384 +384 +768 +15.33 +27.33", all = FALSE)
})

test_that("piecewise accrual and the Weibull shape are shown", {
  out <- capture.output(print(call_with(design_surv, weibull)))
  expect_match(out, "20 from 0, 40 from 6 \\(months\\)", all = FALSE)
  expect_match(out, "Weibull shape 1.4", all = FALSE)
})
