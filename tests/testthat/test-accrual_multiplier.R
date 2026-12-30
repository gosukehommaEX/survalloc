# Expected values: Python. kappa_S is the multiplier with which the r:1 trial
# has the duration of the 1:1 trial (bisection). kappa_F and kappa_R are ratios
# of the total sample sizes of the formulas at the duration of the 1:1 trial.
# kappa_LR is found from the approximate moments of the log-rank statistic by a
# root search for equal power at equal type I error rate and the limit of a
# small effect, without its closed form.
test_that("the multipliers match independent searches", {
  x <- call_with(accrual_multiplier, phase3, r = c(2, 3))
  expect_equal(x$theta, 0.7739195079207923, tolerance = 1e-9)
  expect_equal(x$slope, 0.6735545812852628, tolerance = 1e-6)
  expect_equal(x$result$kappa_F, c(1.0407533799098834, 1.1838594289487634),
               tolerance = 1e-9)
  expect_equal(x$result$kappa_R, c(1.0772074230814035, 1.2483687521447175),
               tolerance = 1e-9)
  expect_equal(x$result$kappa_LR, c(1.1249035928999207, 1.3331619429458155),
               tolerance = 1e-7)
  expect_equal(x$result$kappa_S, c(1.1749129952888921, 1.4240806450205743),
               tolerance = 1e-9)
  x <- call_with(accrual_multiplier, stepwise, r = c(2, 3))
  expect_equal(x$slope, 0.678503547157927, tolerance = 1e-6)
  expect_equal(x$result$kappa_F, c(1.0080809761439902, 1.125999387496845),
               tolerance = 1e-9)
  expect_equal(x$result$kappa_R, c(1.0549515243982717, 1.2088027100413716),
               tolerance = 1e-9)
  expect_equal(x$result$kappa_S, c(1.1996996740886736, 1.4706930775468487),
               tolerance = 1e-9)
  x <- call_with(accrual_multiplier, weibull, r = c(2, 3))
  expect_equal(x$slope, 0.5750443846497255, tolerance = 1e-6)
  expect_equal(x$result$kappa_LR, c(1.126282391311494, 1.3356131401154212),
               tolerance = 1e-7)
  expect_equal(x$result$kappa_S, c(1.1684067606959885, 1.4120189015165736),
               tolerance = 1e-7)
})

test_that("the multiplier of each formula gives the 1:1 duration", {
  columns <- c(schoenfeld = "kappa_S", freedman = "kappa_F",
               rubinstein = "kappa_R")
  for (design in list(phase3, stepwise, weibull)) {
    for (formula in names(columns)) {
      m <- call_with(accrual_multiplier, design, r = c(1.5, 4),
                     formula = formula)
      ratio <- call_with(design_surv, design, r = c(1.5, 4),
                         kappa = m$result[[columns[[formula]]]],
                         formula = formula)$result$tau / m$reference$tau
      expect_equal(ratio, c(1, 1), tolerance = 1e-7)
    }
  }
})

test_that("the order and the geometric mean hold", {
  set.seed(20261229)
  for (i in 1:40) {
    x <- accrual_multiplier(
      HR = runif(1, 0.3, 0.95), hazard_c = runif(1, 0.01, 0.2),
      a_k = c(0, runif(1, 1, 10)), omega_k = runif(2, 5, 100),
      f = runif(1, 0, 36), d = runif(1, 0, 0.4), r = c(1.2, 2, 3, 6),
      alpha = 0.025, power = runif(1, 0.7, 0.95)
    )$result
    expect_true(all(x$kappa_F <= x$kappa_R + 1e-12))
    expect_true(all(x$kappa_R < x$kappa_0))
    expect_true(all(x$kappa_0 < x$kappa_S))
    expect_true(all(x$kappa_S <= x$kappa_S_upper + 1e-12))
    expect_equal(x$kappa_R * x$kappa_S, x$kappa_0^2)
  }
})

test_that("r = 1 needs no faster accrual", {
  x <- call_with(accrual_multiplier, phase3, r = 1)$result
  expect_equal(unlist(x, use.names = FALSE), rep(1, 7))
})

test_that("invalid inputs are rejected", {
  expect_error(call_with(accrual_multiplier, phase3, r = 0.5), "'r'")
  expect_error(call_with(accrual_multiplier, phase3, r = "2"), "'r'")
})
