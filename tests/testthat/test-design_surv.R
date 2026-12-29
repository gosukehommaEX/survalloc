# Expected values: Python, bisection on the expected numbers of events from
# Gauss-Legendre quadrature. The package uses uniroot() on the closed form.
test_that("the durations match independent bisection (constant accrual)", {
  expected <- list(
    schoenfeld = c(15.330732093162183, 15.07091047088452),
    freedman   = c(15.594982527648167, 13.893206371284204),
    rubinstein = c(15.535229439159291, 14.22748468186591)
  )
  for (formula in names(expected)) {
    x <- call_with(design_surv, phase3, r = c(1, 2), kappa = c(1, 1.2),
                   formula = formula)$result
    expect_equal(x$a_K, expected[[!!formula]], tolerance = 1e-9)
    expect_equal(x$tau, x$a_K + 12)
  }
  x <- call_with(design_surv, phase3, r = c(1, 2), kappa = c(1, 1.2))$result
  expect_equal(x$N, c(766.5366046581091, 904.2546282530712), tolerance = 1e-9)
  expect_equal(x$events, c(330.3779139638093, 371.6751532092833),
               tolerance = 1e-9)
  expect_equal(x$n_t / x$n_c, c(1, 2))
  expect_equal(x$n_t + x$n_c, x$N)
  x <- call_with(design_surv, phase3, r = 2, kappa = 1.2,
                 formula = "rubinstein")$result
  expect_equal(x$events, 346.2057727742487, tolerance = 1e-9)
})

test_that("the durations match independent bisection (stepwise accrual)", {
  expected <- list(
    schoenfeld = c(8.520360311344572, 8.519174890546847),
    freedman   = c(8.727338622930631, 7.926199435397061),
    rubinstein = c(8.690656863538013, 8.091243383393937)
  )
  for (formula in names(expected)) {
    x <- call_with(design_surv, stepwise, r = c(1, 2), kappa = c(1, 1.2),
                   formula = formula)$result
    expect_equal(x$a_K, expected[[!!formula]], tolerance = 1e-9)
  }
})

test_that("the durations match independent bisection (Weibull)", {
  x <- call_with(design_surv, weibull, r = c(1, 2), kappa = c(1, 1.2))$result
  expect_equal(x$a_K, c(19.741723544889503, 19.393814447897583),
               tolerance = 1e-7)
})

test_that("accrual may end before the start of the last interval", {
  late <- modifyList(phase3, list(omega_k = c(50, 500)))
  x <- call_with(design_surv, late, a_k = c(0, 100))$result
  expect_equal(x$a_K, call_with(design_surv, phase3)$result$a_K)
})

test_that("a multiplier is the same as faster accrual rates", {
  faster <- modifyList(phase3, list(omega_k = 60))
  expect_equal(call_with(design_surv, phase3, r = 2, kappa = 1.2)$result$a_K,
               call_with(design_surv, faster, r = 2)$result$a_K)
})

test_that("invalid inputs are rejected", {
  bad <- function(...) {
    do.call(design_surv, modifyList(phase3, list(...)))
  }
  expect_error(bad(HR = 1), "'HR'")
  expect_error(bad(omega_k = 0), "'omega_k'")
  expect_error(bad(alpha = 0.5), "'alpha'")
  expect_error(bad(alpha = 0.2, power = 0.1), "'power' must be larger")
  expect_error(bad(shape = 0), "'shape'")
  expect_error(bad(r = -1), "'r'")
  expect_error(bad(kappa = 0), "'kappa'")
  expect_error(bad(r = 1:3, kappa = c(1, 2)), "same length")
  expect_error(bad(formula = "cox"), "should be one of")
  expect_error(bad(time_unit = "days"), "should be one of")
})
