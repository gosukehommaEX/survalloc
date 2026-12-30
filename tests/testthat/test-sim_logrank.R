test_that("the statistic equals the log-rank test of survival", {
  skip_if_not_installed("survival")
  set.seed(1)
  for (i in 1:20) {
    n <- 60
    treat <- rbinom(n, 1, 0.7)
    time  <- rexp(n, 0.1 * 0.6^treat)
    # Rounded times have ties between events and with censored times
    if (i > 10) time <- ceiling(time)
    event <- rbinom(n, 1, 0.7)
    fit <- survival::survdiff(survival::Surv(time, event) ~ treat)
    # Positive when the treatment arm has fewer events than expected
    z <- unname((fit$exp[2] - fit$obs[2]) / sqrt(fit$var[2, 2]))
    expect_equal(survalloc:::.logrank_cpp(time, event, treat), z)
  }
})

# Expected values: separate C++ program with another random number generator and
# its own log-rank code, 1,000,000 trials for each condition.
test_that("the power matches an independent simulation", {
  n_sim <- 8000
  x <- call_with(sim_logrank, phase3, r = 2, kappa = 1.125, n_sim = n_sim,
                 seed = 1)$result
  expected <- c(0.898185, 0.902548)
  expect_true(all(abs(x$reject - expected) < 4 * x$se))
  expect_true(all(abs(x$mean_z - c(3.22792, 3.30630)) < 4 * sqrt(x$var_z / n_sim)))
  expect_equal(x$events, c(330.378, 355.886), tolerance = 0.002)
  expect_equal(x$difference[2], x$reject[2] - x$reject[1])
})

test_that("the type I error rate matches an independent simulation", {
  x <- call_with(sim_logrank, phase3, r = 2, kappa = 1.125, HR_true = 1,
                 n_sim = 8000, seed = 2)$result
  expect_lt(abs(x$reject[2] - 0.026268), 4 * x$se[2])
  expect_lt(abs(x$reject[1] - 0.025), 4 * x$se[1])
})

test_that("the analysis at the target number of events is correct", {
  x <- call_with(sim_logrank, phase3, r = 2, kappa = 1.125, n_sim = 5000,
                 analysis = "events", seed = 3)$result
  expect_equal(x$events, c(330.378, 355.886), tolerance = 1e-4)
  expect_lt(abs(x$reject[2] - 0.902499), 4 * x$se[2])
  expect_equal(x$time[2], 27.3246, tolerance = 0.002)
})

test_that("a delayed treatment effect and Weibull times are simulated", {
  x <- call_with(sim_logrank, phase3, r = 2, kappa = 1.125, n_sim = 5000,
                 effect_delay = 3, seed = 4)$result
  expect_lt(abs(x$reject[2] - 0.701479), 4 * x$se[2])
  # The mean number of events agrees with the closed form of the Weibull design
  d <- call_with(design_surv, weibull)$result
  x <- call_with(sim_logrank, weibull, r = 1, kappa = 1, n_sim = 5000,
                 seed = 5)$result
  expect_equal(x$N, rep(d$N, 2))
  expect_equal(x$events, rep(d$events, 2), tolerance = 0.003)
})

test_that("the default uses the five multipliers for each ratio", {
  x <- call_with(sim_logrank, phase3, r = c(2, 3), n_sim = 10, seed = 1)$result
  m <- call_with(accrual_multiplier, phase3, r = c(2, 3))$result
  expect_equal(x$method, c("1:1", rep(c("kappa_F", "kappa_R", "kappa_LR",
                                        "kappa_0", "kappa_S"), 2)))
  expect_equal(x$kappa[2:6], unlist(m[1, 2:6], use.names = FALSE))
  expect_equal(x$kappa[7:11], unlist(m[2, 2:6], use.names = FALSE))
  expect_equal(x$r, c(1, rep(c(2, 3), each = 5)))
})

test_that("the seed makes the result reproducible", {
  run <- function(...) {
    call_with(sim_logrank, phase3, kappa = 1.2, n_sim = 200, ...)$result
  }
  expect_identical(run(seed = 9), run(seed = 9))
  expect_false(identical(run(seed = 9), run(seed = 10)))
  set.seed(5)
  a <- run()
  b <- run()
  set.seed(5)
  expect_identical(run(), a)
  expect_false(identical(a, b))
  # The random numbers of R are not used when the seed is given
  set.seed(5)
  u <- runif(1)
  set.seed(5)
  run(seed = 9)
  expect_identical(runif(1), u)
})

test_that("the statistics of the simulated trials are returned on request", {
  run <- function(...) {
    call_with(sim_logrank, phase3, kappa = c(1, 1.2), n_sim = 500, seed = 3,
              ...)
  }
  x <- run(statistic = TRUE)
  y <- run()
  expect_null(y$statistic)
  expect_identical(x$result, y$result)
  expect_identical(dim(x$statistic), c(500L, 3L))
  expect_equal(colMeans(x$statistic), x$result$mean_z)
  expect_equal(colMeans(x$statistic > qnorm(0.975)), x$result$reject)
  expect_equal(apply(x$statistic, 2, var) * 499 / 500, x$result$var_z)
})

# Expected value: separate C++ program, 1,000,000 trials under each hypothesis;
# the critical value is the upper 2.5% quantile under the null hypothesis.
test_that("the size-adjusted power matches an independent simulation", {
  run <- function(HR_true, seed) {
    call_with(sim_logrank, phase3, r = 2, kappa = 1.125, HR_true = HR_true,
              n_sim = 8000, seed = seed, statistic = TRUE)$statistic
  }
  critical <- apply(run(1, 11), 2, quantile, probs = 0.975)
  power <- colMeans(sweep(run(0.7, 12), 2, critical) > 0)
  # Standard error 0.6 percentage points, with that of the critical value
  expect_lt(max(abs(power - c(0.898337, 0.898925))), 0.025)
  expect_lt(max(abs(critical - c(1.96404, 1.98138))), 0.1)
})

test_that("invalid inputs are rejected", {
  bad <- function(...) call_with(sim_logrank, phase3, ...)
  expect_error(bad(r = 0.5), "'r'")
  expect_error(bad(kappa = -1), "'kappa'")
  expect_error(bad(n_sim = 0), "'n_sim'")
  expect_error(bad(n_sim = 10.5), "whole numbers")
  expect_error(bad(seed = -1), "'seed'")
  expect_error(bad(HR_true = 0), "'HR_true'")
  expect_error(bad(effect_delay = -1), "'effect_delay'")
  expect_error(bad(statistic = NA), "'statistic'")
  expect_error(bad(analysis = "both"), "should be one of")
})
