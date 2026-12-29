# Expected values: Python, bisection on the multiplier after the delay with the
# expected numbers of events from Gauss-Legendre quadrature.
test_that("the multipliers match independent searches", {
  x <- call_with(accrual_delay, phase3, r = 2, delay = c(3, 6))$result
  expect_equal(x$kappa_S, c(1.2284662392910963, 1.31935502981087),
               tolerance = 1e-9)
  expect_equal(x$kappa_0, c(1.1630778071997803, 1.2276758013983904),
               tolerance = 1e-9)
  expect_equal(x$kappa_0_size, c(1.1554118196037972, 1.2053795449822875),
               tolerance = 1e-9)
  x <- call_with(accrual_delay, stepwise, r = 2, delay = c(3, 6))$result
  expect_equal(x$kappa_S, c(1.2597939752631642, 1.522669450347386),
               tolerance = 1e-9)
  expect_equal(x$kappa_0, c(1.1622836138023143, 1.3255260446415642),
               tolerance = 1e-9)
  expect_equal(x$kappa_0_size, c(1.1526526629273985, 1.2737882499625397),
               tolerance = 1e-9)
})

test_that("the later rates give the duration of the 1:1 trial", {
  x <- call_with(accrual_delay, phase3, r = 3, delay = 4)
  later <- modifyList(phase3, list(omega_k = 50 * c(1, x$result$kappa_S)))
  y <- call_with(design_surv, later, a_k = c(0, 4), r = 3)
  expect_equal(y$result$tau, x$reference$tau, tolerance = 1e-9)
})

test_that("no delay gives the multipliers of accrual_multiplier()", {
  x <- call_with(accrual_delay, weibull, r = c(2, 3), delay = 0)$result
  m <- call_with(accrual_multiplier, weibull, r = c(2, 3))$result
  expect_equal(x$kappa_0, m$kappa_0)
  expect_equal(x$kappa_S, m$kappa_S)
  expect_equal(x$kappa_0_size, m$kappa_0)
})

test_that("invalid inputs are rejected", {
  expect_error(call_with(accrual_delay, phase3, delay = -1), "'delay'")
  expect_error(call_with(accrual_delay, phase3, delay = 16),
               "shorter than the accrual duration")
})
