# Expected values: Python, bisection on the expected numbers of events from
# Gauss-Legendre quadrature.
test_that("the ratios match independent bisection", {
  x <- call_with(duration_ratio, phase3, r = 2, kappa = c(1.2, 1.1749129952888921))
  expect_equal(x$result$ratio,
               c((15.07091047088452 + 12) / (15.330732093162183 + 12), 1),
               tolerance = 1e-9)
  expect_equal(x$reference$tau, 15.330732093162183 + 12, tolerance = 1e-9)
})

test_that("all combinations are computed and the ratio decreases in kappa", {
  x <- call_with(duration_ratio, phase3, r = c(2, 3), kappa = c(1, 1.3, 1.6))
  expect_equal(x$result$r, rep(c(2, 3), each = 3))
  expect_equal(x$result$kappa, rep(c(1, 1.3, 1.6), 2))
  expect_true(all(diff(x$result$ratio[1:3]) < 0))
  # Without faster accrual the unequal trial is longer
  expect_true(all(x$result$ratio[c(1, 4)] > 1))
})

test_that("invalid inputs are rejected", {
  expect_error(call_with(duration_ratio, phase3, kappa = 0), "'kappa'")
  expect_error(call_with(duration_ratio, phase3, r = 0, kappa = 1), "'r'")
})
