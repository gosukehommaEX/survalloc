# Expected values: Python, Gauss-Legendre quadrature over the entry time and,
# inside, over the event time (event density times dropout survival). The
# package uses the closed form (exponential) or one single integral (Weibull).
test_that("the probabilities match independent numerical integration", {
  expect_equal(prob_event(c(0.7, 1), log(2) / 18, a_K = 20, f = 12, d = 0.1),
               c(0.4032995531057397, 0.5157546630303416), tolerance = 1e-10)
  expect_equal(prob_event(c(0.6, 1), log(2) / 9, a_k = c(0, 3, 6),
                          omega_k = c(10, 20, 30), a_K = 10, f = 6, d = 0.05),
               c(0.35605354598160166, 0.5153427848545642), tolerance = 1e-10)
  expect_equal(prob_event(1, 0.01, a_K = 78, f = 52, d = 0.2,
                          time_unit = "weeks"),
               0.4993700220314343, tolerance = 1e-10)
})

test_that("accrual may end before the start of the last interval", {
  expect_equal(prob_event(c(0.6, 1), log(2) / 9, a_k = c(0, 3, 6),
                          omega_k = c(10, 20, 30), a_K = 4, f = 6, d = 0.05),
               c(0.2936773208685289, 0.4383842946616982), tolerance = 1e-10)
})

test_that("Weibull survival times with dropout are supported", {
  expect_equal(prob_event(c(0.7, 1), 0.05, a_k = c(0, 6), omega_k = c(20, 40),
                          a_K = 15, f = 12, d = 0.15, shape = 1.4),
               c(0.3998670712986714, 0.508627833510113), tolerance = 1e-8)
  expect_equal(prob_event(c(0.7, 1), 0.05, a_k = c(0, 6), omega_k = c(20, 40),
                          a_K = 15, f = 12, d = 0.15, shape = 0.7),
               c(0.43865510016285925, 0.5573225059350251), tolerance = 1e-8)
})

test_that("limits are correct", {
  # Very long follow-up without dropout: every event is observed
  expect_equal(prob_event(1, 0.05, a_K = 1, f = 1e4), 1, tolerance = 1e-10)
  # Only the ratios of the accrual rates matter
  expect_equal(prob_event(1, 0.05, c(0, 3), c(1, 2), a_K = 8, f = 2),
               prob_event(1, 0.05, c(0, 3), c(10, 20), a_K = 8, f = 2))
})

test_that("invalid inputs are rejected", {
  expect_error(prob_event(0, 0.05, a_K = 10, f = 1), "'HR'")
  expect_error(prob_event(1, -1, a_K = 10, f = 1), "'hazard_c'")
  expect_error(prob_event(1, 0.05, a_K = 10, f = -1), "'f'")
  expect_error(prob_event(1, 0.05, a_K = 10, f = 1, d = 1), "'d'")
  expect_error(prob_event(1, 0.05, a_k = c(1, 3), omega_k = c(1, 1), a_K = 10,
                          f = 1), "'a_k'")
  expect_error(prob_event(1, 0.05, a_k = c(0, 3), omega_k = 1, a_K = 10, f = 1),
               "same length")
  expect_error(prob_event(1, 0.05, a_K = NA_real_, f = 1), "'a_K'")
  expect_error(prob_event(1, 0.05, a_K = c(1, 2), f = 1), "'a_K'")
})
