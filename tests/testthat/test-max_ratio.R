# Expected values: Python, bisection on the allocation ratio.
test_that("the ratios match independent bisection", {
  x <- max_ratio(c(1.1, 1.25, 1.5), c(0.6, 0.8))
  expect_equal(x$HR, rep(c(0.6, 0.8), each = 3))
  expect_equal(x$r_0, rep(c(1.8633249580710811, 2.618033988749895,
                            3.7320508075688776), 2), tolerance = 1e-10)
  expect_equal(x$r_guaranteed,
               c(1.5146551648522304, 2.08089022098072, 2.9226350389959004,
                 1.68091495491367, 2.350639992828272, 3.3411739152702546),
               tolerance = 1e-9)
})

test_that("the limits give back the multiplier", {
  kappa <- c(1, 1.05, 1.3, 2, 5)
  x <- max_ratio(kappa, 0.7)
  expect_equal((1 + x$r_0)^2 / (4 * x$r_0), kappa)
  # The r:1 trial is not longer at the guaranteed ratio and longer above r_0
  for (design in list(phase3, weibull)) {
    ratio <- call_with(duration_ratio, design, r = x$r_guaranteed[3],
                       kappa = 1.3)$result$ratio
    expect_lte(ratio, 1)
    ratio <- call_with(duration_ratio, design, r = x$r_0[3] * 1.001,
                       kappa = 1.3)$result$ratio
    expect_gt(ratio, 1)
  }
})

test_that("a multiplier of 1 allows equal allocation only", {
  x <- max_ratio(1, 0.7)
  expect_equal(c(x$r_guaranteed, x$r_0), c(1, 1))
})

test_that("invalid inputs are rejected", {
  expect_error(max_ratio(0.9, 0.7), "'kappa'")
  expect_error(max_ratio(1.2, 1), "'HR'")
})
