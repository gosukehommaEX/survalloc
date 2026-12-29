test_that("the plot is drawn and the object is returned invisibly", {
  pdf(NULL)
  on.exit(dev.off())
  x <- call_with(sim_logrank, phase3, r = c(2, 3), n_sim = 50, seed = 1)
  before <- par(no.readonly = TRUE)
  res <- withVisible(plot(x))
  expect_false(res$visible)
  expect_identical(res$value, x)
  # The user can replace the labels, and the settings are unchanged
  expect_no_error(plot(x, main = "Title", xlab = "x"))
  expect_identical(par("mfrow"), before$mfrow)
  expect_identical(par("mar"), before$mar)
})

test_that("an object with a single value is drawn", {
  pdf(NULL)
  on.exit(dev.off())
  expect_no_error(plot(call_with(sim_logrank, phase3, r = 2, kappa = 1.2, n_sim = 50, seed = 1)))
})
