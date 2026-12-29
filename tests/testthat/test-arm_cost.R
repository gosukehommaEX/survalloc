test_that("the arm sizes follow from the designs", {
  # Compared with the sample sizes of design_surv(), which are solved for the
  # duration, at the multiplier that keeps the duration
  m <- call_with(accrual_multiplier, phase3, r = 3)
  one <- m$reference
  three <- call_with(design_surv, phase3, r = 3, kappa = m$result$kappa_S)$result
  x <- arm_cost(3, m$result$kappa_S, cost_t = 2, cost_c = 5, N = one$N)$result
  expect_equal(x$n_t, three$n_t, tolerance = 1e-9)
  expect_equal(x$n_c, three$n_c, tolerance = 1e-9)
  expect_equal(x$ratio_t, three$n_t / one$n_t, tolerance = 1e-9)
  expect_equal(x$ratio_c, three$n_c / one$n_c, tolerance = 1e-9)
  expect_equal(x$ratio_cost, (2 * three$n_t + 5 * three$n_c) /
                 (2 * one$n_t + 5 * one$n_c), tolerance = 1e-9)
})

test_that("the default multiplier gives the closed forms", {
  r <- c(1, 1.5, 2, 3)
  x <- arm_cost(r)$result
  expect_equal(x$ratio_t, (1 + r) / 2)
  expect_equal(x$ratio_c, (1 + r) / (2 * r))
  expect_equal(x$ratio_N, (x$ratio_t + x$ratio_c) / 2)
  expect_null(x$n_t)
})

test_that("the cost is lower exactly for r below the ratio of the costs", {
  x <- arm_cost(c(1.1, 1.4, 1.5, 1.6, 3), cost_t = 2, cost_c = 3)$result
  expect_true(all(x$ratio_cost[1:2] < 1))
  expect_equal(x$ratio_cost[3], 1)
  expect_true(all(x$ratio_cost[4:5] > 1))
})

test_that("invalid inputs are rejected", {
  expect_error(arm_cost(0), "'r'")
  expect_error(arm_cost(2, kappa = -1), "'kappa'")
  expect_error(arm_cost(c(1, 2, 3), kappa = c(1, 2)), "length of 'r'")
  expect_error(arm_cost(2, cost_t = 0), "'cost_t'")
  expect_error(arm_cost(2, N = -5), "'N'")
})
