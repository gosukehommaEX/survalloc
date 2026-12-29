# Expected values: Python, bisection on the fraction of the expected events from
# Gauss-Legendre quadrature.
test_that("the times match independent bisection", {
  x <- call_with(interim_time, phase3, r = 3)$result
  expect_equal(x$time_1, c(15.799633945920714, 20.871977372536968),
               tolerance = 1e-8)
  expect_equal(x$time_r, c(15.909927316718365, 20.988076250736665),
               tolerance = 1e-8)
  expect_equal(x$difference, x$time_r - x$time_1)
  x <- call_with(interim_time, stepwise, r = 3)$result
  expect_equal(x$time_1, c(9.252219269274171, 11.650529239371899),
               tolerance = 1e-8)
  expect_equal(x$time_r, c(9.321064858199382, 11.718243162545281),
               tolerance = 1e-8)
})

test_that("all events are reached at the end of the trial", {
  x <- call_with(interim_time, phase3, r = c(1, 2), fraction = 1)
  expect_equal(x$result$time_1, rep(x$reference$tau, 2))
  expect_equal(x$result$time_r, rep(x$reference$tau, 2))
})

test_that("invalid inputs are rejected", {
  expect_error(call_with(interim_time, phase3, fraction = 0), "'fraction'")
  expect_error(call_with(interim_time, phase3, fraction = 1.1), "'fraction'")
})
